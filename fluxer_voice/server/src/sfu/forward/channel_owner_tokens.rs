// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;

struct TokenChannelBinding {
    channel: Arc<str>,
    key: SessionKey,
    expires_at: Instant,
    expiry_id: u64,
}

struct TokenChannelSnapshot {
    channel: Arc<str>,
    expires_at: Instant,
    expiry_id: u64,
}

pub(super) struct TokenChannels {
    bindings_max: usize,
    bindings: HashMap<ConnectTokenDigest, TokenChannelBinding>,
    expiries: BTreeMap<(Instant, u64), ConnectTokenDigest>,
    by_channel: HashMap<Arc<str>, HashSet<ConnectTokenDigest>>,
    by_session: HashMap<Arc<str>, HashMap<SessionKey, ConnectTokenDigest>>,
    next_expiry_id: u64,
}

impl TokenChannels {
    pub(super) fn new(bindings_max: usize) -> Self {
        assert!(bindings_max > 0);
        Self {
            bindings_max,
            bindings: HashMap::new(),
            expiries: BTreeMap::new(),
            by_channel: HashMap::new(),
            by_session: HashMap::new(),
            next_expiry_id: 0,
        }
    }
}

impl ChannelOwners {
    pub fn register_token_channel(
        &self,
        token: ConnectTokenDigest,
        channel: &str,
        key: &SessionKey,
    ) {
        assert!(!channel.is_empty());
        let now = crate::clock::now();
        let mut routes = lock_connect_routes(&self.connect_routes);
        let mut tokens = lock_token_channels(&self.token_channels);
        assert!(!tokens.bindings.contains_key(&token));
        let channel: Arc<str> = Arc::from(channel);
        let previous = tokens
            .by_session
            .get(channel.as_ref())
            .and_then(|sessions| sessions.get(key))
            .copied();
        if let Some(previous) = previous {
            let binding = remove_token_channel_binding(&mut tokens, previous)
                .expect("indexed session token binding must remain present");
            assert_eq!(binding.channel, channel);
            assert_eq!(&binding.key, key);
            assert_eq!(routes.remove(&previous), Some(self.worker_index));
        } else {
            assert!(tokens.bindings.len() < tokens.bindings_max);
        }
        tokens.next_expiry_id = tokens
            .next_expiry_id
            .checked_add(1)
            .expect("token channel expiry identifier exhausted");
        let expiry_id = tokens.next_expiry_id;
        let expires_at = now
            .checked_add(QUIC_CONNECT_TOKEN_TTL)
            .expect("token channel expiry must fit monotonic time");
        assert!(routes.insert(token, self.worker_index).is_none());
        assert!(
            tokens
                .expiries
                .insert((expires_at, expiry_id), token)
                .is_none()
        );
        assert!(
            tokens
                .by_channel
                .entry(Arc::clone(&channel))
                .or_default()
                .insert(token)
        );
        assert!(
            tokens
                .by_session
                .entry(Arc::clone(&channel))
                .or_default()
                .insert(key.clone(), token)
                .is_none()
        );
        assert!(
            tokens
                .bindings
                .insert(
                    token,
                    TokenChannelBinding {
                        channel,
                        key: key.clone(),
                        expires_at,
                        expiry_id,
                    },
                )
                .is_none()
        );
        assert!(tokens.bindings.len() <= tokens.bindings_max);
    }

    pub async fn claim_connect_token(
        &self,
        token: ConnectTokenDigest,
    ) -> Option<ClaimedConnectToken> {
        let snapshot = snapshot_token_channel(&lock_token_channels(&self.token_channels), token)?;
        let Some(graph) = self.graph_for_channel(snapshot.channel.as_ref()) else {
            let claimed = claim_token_channel(
                self.worker_index,
                &self.connect_routes,
                &self.token_channels,
                token,
                &snapshot,
            );
            drop(claimed);
            return None;
        };
        let mut graph_guard = graph.lock();
        let binding = claim_token_channel(
            self.worker_index,
            &self.connect_routes,
            &self.token_channels,
            token,
            &snapshot,
        )?;
        let graph_binding = graph_guard.remove_quic_token_binding(token)?;
        assert!(graph_guard.session_generation_matches(
            graph_binding.channel.as_ref(),
            &graph_binding.key,
            graph_binding.generation,
        ));
        assert_eq!(binding.channel, snapshot.channel);
        assert_eq!(binding.expires_at, snapshot.expires_at);
        assert_eq!(binding.expiry_id, snapshot.expiry_id);
        assert_eq!(graph_binding.channel, binding.channel);
        let now = crate::clock::now();
        if now >= binding.expires_at {
            return None;
        }
        if now >= graph_binding.expires_at {
            return None;
        }
        drop(graph_guard);
        Some(ClaimedConnectToken {
            graph,
            binding: graph_binding,
        })
    }

    pub fn purge_expired_token_channels(&self, now: Instant) {
        let mut routes = lock_connect_routes(&self.connect_routes);
        let mut tokens = lock_token_channels(&self.token_channels);
        for _ in 0..TOKEN_EXPIRY_PURGE_MAX {
            let Some((&(expires_at, expiry_id), &token)) = tokens.expiries.first_key_value() else {
                break;
            };
            if now < expires_at {
                break;
            }
            let binding = remove_token_channel_binding(&mut tokens, token)
                .expect("token expiry must reference a live channel binding");
            assert_eq!(binding.expiry_id, expiry_id);
            assert_eq!(binding.expires_at, expires_at);
            assert!(routes.remove(&token).is_some());
        }
    }

    pub(super) fn purge_token_channel(&self, channel: &str) {
        let mut routes = lock_connect_routes(&self.connect_routes);
        let mut tokens = lock_token_channels(&self.token_channels);
        let Some(channel_tokens) = tokens.by_channel.get(channel).cloned() else {
            return;
        };
        for token in channel_tokens {
            let binding = remove_token_channel_binding(&mut tokens, token)
                .expect("channel token index must reference a live binding");
            assert_eq!(binding.channel.as_ref(), channel);
            assert!(routes.remove(&token).is_some());
        }
    }

    pub(crate) fn purge_token_session(&self, channel: &str, key: &SessionKey) {
        let mut routes = lock_connect_routes(&self.connect_routes);
        let mut tokens = lock_token_channels(&self.token_channels);
        let token = tokens
            .by_session
            .get(channel)
            .and_then(|sessions| sessions.get(key))
            .copied();
        let Some(token) = token else {
            return;
        };
        let binding = remove_token_channel_binding(&mut tokens, token)
            .expect("session token index must reference a live binding");
        assert_eq!(binding.channel.as_ref(), channel);
        assert_eq!(&binding.key, key);
        assert_eq!(routes.remove(&token), Some(self.worker_index));
    }
}

fn lock_token_channels(
    channels: &std::sync::Mutex<TokenChannels>,
) -> std::sync::MutexGuard<'_, TokenChannels> {
    channels.lock().expect("token channel lock poisoned")
}

fn remove_token_from_channel_index(
    tokens: &mut TokenChannels,
    token: ConnectTokenDigest,
    channel: &Arc<str>,
) {
    let channel_tokens = tokens
        .by_channel
        .get_mut(channel)
        .expect("token channel binding must have a channel index");
    assert!(channel_tokens.remove(&token));
    let remove_channel = channel_tokens.is_empty();
    if remove_channel {
        assert!(tokens.by_channel.remove(channel).is_some());
    }
}

fn remove_token_channel_binding(
    tokens: &mut TokenChannels,
    token: ConnectTokenDigest,
) -> Option<TokenChannelBinding> {
    let binding = tokens.bindings.remove(&token)?;
    assert!(
        tokens
            .expiries
            .remove(&(binding.expires_at, binding.expiry_id))
            .is_some()
    );
    remove_token_from_channel_index(tokens, token, &binding.channel);
    let session_tokens = tokens
        .by_session
        .get_mut(&binding.channel)
        .expect("token channel binding must have a session index");
    assert!(session_tokens.remove(&binding.key) == Some(token));
    let remove_channel = session_tokens.is_empty();
    if remove_channel {
        assert!(tokens.by_session.remove(&binding.channel).is_some());
    }
    Some(binding)
}

fn snapshot_token_channel(
    tokens: &TokenChannels,
    token: ConnectTokenDigest,
) -> Option<TokenChannelSnapshot> {
    let binding = tokens.bindings.get(&token)?;
    Some(TokenChannelSnapshot {
        channel: Arc::clone(&binding.channel),
        expires_at: binding.expires_at,
        expiry_id: binding.expiry_id,
    })
}

fn claim_token_channel(
    worker_index: u16,
    connect_routes: &ConnectRoutes,
    token_channels: &std::sync::Mutex<TokenChannels>,
    token: ConnectTokenDigest,
    snapshot: &TokenChannelSnapshot,
) -> Option<TokenChannelBinding> {
    let mut routes = lock_connect_routes(connect_routes);
    let mut tokens = lock_token_channels(token_channels);
    let route_worker = routes.get(&token).copied();
    let current = tokens.bindings.get(&token);
    match (route_worker, current) {
        (None, None) => return None,
        (Some(route_worker), Some(current)) => {
            assert_eq!(route_worker, worker_index);
            if current.expiry_id != snapshot.expiry_id {
                return None;
            }
        }
        _ => panic!("connect route and token channel binding must share ownership"),
    }
    let binding = remove_token_channel_binding(&mut tokens, token)
        .expect("observed token channel binding remains present");
    assert_eq!(routes.remove(&token), Some(worker_index));
    Some(binding)
}
