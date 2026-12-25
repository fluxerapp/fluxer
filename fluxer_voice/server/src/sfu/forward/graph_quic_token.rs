// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;

impl ChannelGraph {
    pub fn register_quic_token(
        &mut self,
        token: ConnectTokenDigest,
        channel: &str,
        key: SessionKey,
        generation: u64,
    ) {
        assert!(!channel.is_empty());
        assert!(self.session_generation_matches(channel, &key, generation));
        assert!(!self.quic_tokens.contains_key(&token));
        assert!(!self.quic_tokens_by_session.contains_key(&key));
        let now = crate::clock::now();
        self.purge_expired_connect_tokens(now);
        self.next_quic_token_expiry_id = self
            .next_quic_token_expiry_id
            .checked_add(1)
            .expect("QUIC token expiry identifier exhausted");
        let expiry_id = self.next_quic_token_expiry_id;
        let expires_at = now
            .checked_add(QUIC_CONNECT_TOKEN_TTL)
            .expect("QUIC token expiry must fit monotonic time");
        let channel: Arc<str> = Arc::from(channel);
        assert!(
            self.quic_token_expiries
                .insert((expires_at, expiry_id), token)
                .is_none()
        );
        assert!(
            self.quic_tokens_by_channel
                .entry(Arc::clone(&channel))
                .or_default()
                .insert(token)
        );
        assert!(
            self.quic_tokens_by_session
                .entry(key.clone())
                .or_default()
                .insert(token)
        );
        assert!(
            self.quic_tokens
                .insert(
                    token,
                    QuicTokenBinding {
                        channel,
                        key,
                        generation,
                        expires_at,
                        expiry_id,
                    },
                )
                .is_none()
        );
    }

    fn attach_claimed_quic(
        &mut self,
        binding: QuicTokenBinding,
        handle: QuicHandle,
    ) -> Option<(Arc<str>, SessionKey, Option<MediaWriteBarrier>)> {
        let now = crate::clock::now();
        if now >= binding.expires_at {
            return None;
        }
        let entry = self.channels.get_mut(binding.channel.as_ref())?;
        let session_handle = claimed_quic_session_handle(entry, &binding)?;
        let receive_enabled = entry.sessions.get_handle(session_handle)?.can_receive();
        let barrier = entry
            .sessions
            .get_handle_mut(session_handle)?
            .bind_quic(handle, now);
        entry
            .sinks
            .connected_media
            .attach(session_handle, receive_enabled);
        entry.invalidate_subscriber_video_admissions_for_transport(&binding.key, now);
        entry.request_bound_publisher_keyframes(&binding.key, now);
        Some((binding.channel, binding.key, barrier))
    }

    pub(super) fn remove_quic_token_binding(
        &mut self,
        token: ConnectTokenDigest,
    ) -> Option<QuicTokenBinding> {
        let binding = self.quic_tokens.remove(&token)?;
        assert!(
            self.quic_token_expiries
                .remove(&(binding.expires_at, binding.expiry_id))
                .is_some()
        );
        let channel_tokens = self
            .quic_tokens_by_channel
            .get_mut(&binding.channel)
            .expect("QUIC token binding must have a channel index");
        assert!(channel_tokens.remove(&token));
        let remove_channel = channel_tokens.is_empty();
        if remove_channel {
            assert!(
                self.quic_tokens_by_channel
                    .remove(&binding.channel)
                    .is_some()
            );
        }
        let session_tokens = self
            .quic_tokens_by_session
            .get_mut(&binding.key)
            .expect("QUIC token binding must have a session index");
        assert!(session_tokens.remove(&token));
        let remove_session = session_tokens.is_empty();
        if remove_session {
            assert!(self.quic_tokens_by_session.remove(&binding.key).is_some());
        }
        Some(binding)
    }

    pub(super) fn purge_expired_connect_tokens(&mut self, now: Instant) {
        for _ in 0..TOKEN_EXPIRY_PURGE_MAX {
            let Some((&(expires_at, expiry_id), token)) =
                self.quic_token_expiries.first_key_value()
            else {
                break;
            };
            if now < expires_at {
                break;
            }
            let token = *token;
            if self
                .quic_tokens
                .get(&token)
                .is_some_and(|binding| binding.expiry_id == expiry_id)
            {
                assert!(self.remove_quic_token_binding(token).is_some());
            } else {
                assert!(
                    self.quic_token_expiries
                        .remove(&(expires_at, expiry_id))
                        .is_some()
                );
            }
        }
    }

    pub(super) fn purge_session_connect_tokens(&mut self, key: &SessionKey) {
        let Some(tokens) = self.quic_tokens_by_session.get(key).cloned() else {
            return;
        };
        assert_eq!(tokens.len(), 1);
        for token in tokens {
            assert!(self.remove_quic_token_binding(token).is_some());
        }
    }

    pub fn remove_quic_session_if_current(
        &mut self,
        channel: &str,
        key: &SessionKey,
        session_id: u64,
    ) -> bool {
        if session_id == 0 || channel.is_empty() {
            return false;
        }
        let generation = self
            .channels
            .get(channel)
            .and_then(|entry| entry.sessions.get(key))
            .filter(|session| {
                session
                    .quic
                    .as_ref()
                    .is_some_and(|handle| handle.id() == session_id)
            })
            .map(|session| session.generation);
        let Some(generation) = generation else {
            return false;
        };
        assert!(self.remove_session(channel, key));
        self.emit_media_disconnected(channel, key, generation);
        true
    }

    pub fn quic_session_is_current(
        &self,
        channel: &str,
        key: &SessionKey,
        session_id: u64,
    ) -> bool {
        session_id != 0
            && self
                .channels
                .get(channel)
                .and_then(|entry| entry.sessions.get(key))
                .and_then(|session| session.quic.as_ref())
                .is_some_and(|handle| handle.id() == session_id)
    }

    pub(crate) fn forget_keyframe_requests_before_first_datagram(
        &mut self,
        channel: &str,
        key: &SessionKey,
        session_id: u64,
        now: Instant,
    ) {
        if !self.quic_session_is_current(channel, key, session_id) {
            return;
        }
        let Some(entry) = self.channels.get_mut(channel) else {
            return;
        };
        let Some(ssrcs) = entry.sessions.get(key).map(Session::routing_ssrcs) else {
            return;
        };
        for ssrc in ssrcs {
            entry
                .tracking
                .keyframe_pli_last
                .forget_relay_before(ssrc, now);
        }
    }
}

fn claimed_quic_session_handle(
    channel: &Channel,
    binding: &QuicTokenBinding,
) -> Option<SessionHandle> {
    let handle = channel.sessions.handle_for_key(&binding.key)?;
    let session = channel.sessions.get_handle(handle)?;
    if session.generation != binding.generation {
        return None;
    }
    Some(handle)
}

impl ClaimedConnectToken {
    pub(crate) fn graph(&self) -> SharedChannelGraph {
        Arc::clone(&self.graph)
    }

    pub(crate) fn media_connected(&self) -> Option<Outbound> {
        Some(Outbound::MediaConnected {
            channel_id: self.binding.channel.parse().ok()?,
            user_id: self.binding.key.user_id.parse().ok()?,
            session_id: self.binding.key.session_id.to_string(),
            generation: self.binding.generation,
        })
    }

    pub(crate) fn attach(
        self,
        handle: QuicHandle,
    ) -> Option<(Arc<str>, SessionKey, Option<MediaWriteBarrier>)> {
        let Self { graph, binding } = self;
        graph.lock().attach_claimed_quic(binding, handle)
    }
}
