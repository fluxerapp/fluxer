// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;
use crate::sfu::caps::VideoEncodeCeiling;
use crate::sfu::qos::{RoomQosPolicy, SessionContention};

impl ChannelGraph {
    pub fn video_encode_ceiling(&self) -> VideoEncodeCeiling {
        self.voice_caps.video_encode_ceiling
    }

    pub(super) fn with_shared_worker_resources(resources: WorkerChannelResources) -> Self {
        let WorkerChannelResources {
            worker_index,
            quic_port,
            voice_caps,
            egress,
            qos,
            ssrc_channel,
            events,
            retired_metrics,
            provisioned_session_capacity,
        } = resources;
        Self {
            channels: HashMap::new(),
            periodic_maintenance: ChannelPeriodicMaintenanceOwner::new(),
            publisher_sink_maintenance_channels: VecDeque::new(),
            publisher_sink_maintenance_channels_pending: HashSet::new(),
            publisher_sink_maintenance_pump_running: false,
            ssrc_channel,
            ssrc_route_graph_owner: next_ssrc_route_graph_owner(),
            quic_tokens: HashMap::new(),
            quic_token_expiries: BTreeMap::new(),
            quic_tokens_by_channel: HashMap::new(),
            quic_tokens_by_session: HashMap::new(),
            next_quic_token_expiry_id: 0,
            metrics: ChannelMetrics::new(worker_index, quic_port, retired_metrics),
            events,
            voice_caps,
            egress,
            qos,
            provisioned_session_capacity,
            spanned_channels: Arc::default(),
        }
    }

    pub fn channel_for_ssrc(&self, ssrc: u32) -> Option<Arc<str>> {
        read_ssrc_routes(&self.ssrc_channel)
            .get(&ssrc)
            .map(|route| Arc::clone(&route.channel))
    }

    pub(crate) fn try_claim_ssrcs(&self, channel: &str, ssrcs: &[u32]) -> bool {
        for (index, ssrc) in ssrcs.iter().enumerate() {
            assert!(*ssrc != 0);
            assert!(!ssrcs[..index].contains(ssrc));
        }
        let mut routes = write_ssrc_routes(&self.ssrc_channel);
        if ssrcs.iter().any(|ssrc| routes.contains_key(ssrc)) {
            return false;
        }
        for ssrc in ssrcs {
            assert!(
                routes
                    .insert(
                        *ssrc,
                        SsrcRoute {
                            channel: Arc::from(channel),
                            graph_owner: self.ssrc_route_graph_owner,
                        },
                    )
                    .is_none()
            );
        }
        true
    }

    pub(crate) fn release_claimed_ssrcs(&self, channel: &str, ssrcs: &[u32]) {
        let mut routes = write_ssrc_routes(&self.ssrc_channel);
        for ssrc in ssrcs {
            let route = routes
                .get(ssrc)
                .expect("claimed SSRC route must remain registered");
            assert_eq!(route.graph_owner, self.ssrc_route_graph_owner);
            assert_eq!(route.channel.as_ref(), channel);
        }
        for ssrc in ssrcs {
            assert!(routes.remove(ssrc).is_some());
        }
    }

    pub(super) fn unregister_ssrc(&self, ssrc: u32, channel: &str) {
        let mut routes = write_ssrc_routes(&self.ssrc_channel);
        if routes.get(&ssrc).is_some_and(|route| {
            route.graph_owner == self.ssrc_route_graph_owner && route.channel.as_ref() == channel
        }) {
            routes.remove(&ssrc);
        }
    }

    pub(super) fn first_conflicting_ssrc(
        routes: &HashMap<u32, SsrcRoute>,
        graph_owner: u64,
        channel: &str,
        ssrcs: impl IntoIterator<Item = u32>,
    ) -> Option<u32> {
        ssrcs.into_iter().find(|ssrc| {
            *ssrc != 0
                && routes.get(ssrc).is_some_and(|route| {
                    route.graph_owner != graph_owner || route.channel.as_ref() != channel
                })
        })
    }

    pub(super) fn commit_ssrc_route_replacement(
        routes: &mut HashMap<u32, SsrcRoute>,
        graph_owner: u64,
        channel: &str,
        previous: &[u32],
        current: &[u32],
    ) {
        for ssrc in previous {
            if *ssrc == 0 || current.contains(ssrc) {
                continue;
            }
            if routes.get(ssrc).is_some_and(|route| {
                route.graph_owner == graph_owner && route.channel.as_ref() == channel
            }) {
                assert!(routes.remove(ssrc).is_some());
            }
        }
        for ssrc in current {
            if *ssrc == 0 {
                continue;
            }
            match routes.get(ssrc) {
                Some(route) => {
                    assert_eq!(route.graph_owner, graph_owner);
                    assert_eq!(route.channel.as_ref(), channel);
                }
                None => {
                    assert!(
                        routes
                            .insert(
                                *ssrc,
                                SsrcRoute {
                                    channel: Arc::from(channel),
                                    graph_owner,
                                },
                            )
                            .is_none()
                    );
                }
            }
        }
    }

    pub fn create_channel(&mut self, channel_key: &str) {
        if self.channels.contains_key(channel_key) {
            return;
        }
        let ceiling = self.voice_caps.video_bitrate_ceiling_bps;
        let channel_key: Arc<str> = Arc::from(channel_key);
        let mut channel = Channel::new(
            ceiling,
            self.provisioned_session_capacity.clone(),
            self.voice_caps.audio_forward_max,
        );
        channel.attach_qos(&channel_key, Arc::clone(self.egress.qos()));
        assert!(
            self.channels
                .insert(Arc::clone(&channel_key), channel)
                .is_none()
        );
        self.periodic_maintenance
            .register_channel(channel_key, crate::clock::now());
    }

    pub(super) fn detach_channel(&mut self, channel_key: &str) -> Option<DetachedChannel> {
        let channel = self.channels.remove(channel_key)?;
        self.periodic_maintenance.unregister_channel(channel_key);
        self.egress.forget_channel(channel_key);
        let tokens = self
            .quic_tokens_by_channel
            .get(channel_key)
            .cloned()
            .unwrap_or_default()
            .into_iter();
        Some(DetachedChannel { channel, tokens })
    }

    pub fn channel_is_empty(&self, channel_key: &str) -> bool {
        match self.channels.get(channel_key) {
            Some(channel) => channel.sessions.is_empty(),
            None => true,
        }
    }

    pub fn channel_ref(&self, channel: &str) -> Option<&Channel> {
        self.channels.get(channel)
    }

    pub fn set_session_contention(
        &mut self,
        channel: &str,
        key: &SessionKey,
        contention: SessionContention,
    ) -> bool {
        let Some(entry) = self.channels.get_mut(channel) else {
            return false;
        };
        entry.set_session_contention(key, contention)
    }

    pub fn set_session_receive_budget(
        &mut self,
        channel: &str,
        key: &SessionKey,
        budget: Option<fluxer_voice_protocol::qos::MediaReceiveBudget>,
        sink_state: bool,
    ) -> bool {
        let now = crate::clock::now();
        let changed_publishers = {
            let Some(entry) = self.channels.get_mut(channel) else {
                return false;
            };
            if !entry.set_session_receive_budget(key, budget, sink_state) {
                return false;
            }
            entry
                .advance_video_admission_reconciliation(now, CHANNEL_GRAPH_PERIODIC_WORK_MAX)
                .changed_publishers
        };
        for publisher in changed_publishers {
            self.refresh_publisher_layer_wants(channel, &publisher);
        }
        self.flush_media_sink_states(channel);
        self.schedule_periodic_channel_work(channel);
        true
    }

    pub fn set_camera_paused(&mut self, channel: &str, key: &SessionKey, paused: bool) -> bool {
        let now = crate::clock::now();
        let changed_publishers = {
            let Some(entry) = self.channels.get_mut(channel) else {
                return false;
            };
            if !entry.set_camera_paused(key, paused) {
                return false;
            }
            entry
                .advance_video_admission_reconciliation(now, CHANNEL_GRAPH_PERIODIC_WORK_MAX)
                .changed_publishers
        };
        for publisher in changed_publishers {
            self.refresh_publisher_layer_wants(channel, &publisher);
        }
        self.flush_media_sink_states(channel);
        self.schedule_periodic_channel_work(channel);
        true
    }

    pub(super) fn flush_media_sink_states(&mut self, channel: &str) {
        let Some(entry) = self.channels.get_mut(channel) else {
            return;
        };
        let states = entry.take_sink_states();
        if states.is_empty() {
            return;
        }
        let Ok(channel_id) = channel.parse::<u64>() else {
            self.events.record_drop();
            return;
        };
        let mut undelivered = Vec::new();
        for (subscriber, generation, sinks) in states {
            let Ok(user_id) = subscriber.user_id.parse() else {
                self.events.record_drop();
                continue;
            };
            let delivered = self.events.emit(Outbound::MediaSinkState {
                channel_id,
                subscriber: crate::sfu::control::proto::SessionRef {
                    user_id,
                    session_id: subscriber.session_id.to_string(),
                    generation,
                },
                sinks,
            });
            if !delivered {
                undelivered.push(subscriber);
            }
        }
        if let Some(entry) = self.channels.get_mut(channel) {
            for subscriber in undelivered {
                entry.resend_sink_state(&subscriber);
            }
        }
    }

    pub fn set_room_qos(&mut self, channel: &str, policy: RoomQosPolicy) -> bool {
        let Some(entry) = self.channels.get_mut(channel) else {
            return false;
        };
        entry.set_room_qos(policy);
        true
    }

    pub fn set_channel_mesh(&mut self, channel: &str, mesh: bool) -> bool {
        let Some(entry) = self.channels.get(channel) else {
            return false;
        };
        entry.mesh.store(mesh, std::sync::atomic::Ordering::Release);
        true
    }

    pub(crate) fn channel_mesh(&self, channel: &str) -> Option<Arc<std::sync::atomic::AtomicBool>> {
        self.channels
            .get(channel)
            .map(|entry| Arc::clone(&entry.mesh))
    }

    pub(crate) fn take_teardown_barriers(&mut self, channel: &str) -> Vec<MediaWriteBarrier> {
        self.channels
            .get_mut(channel)
            .map(Channel::take_teardown_barriers)
            .unwrap_or_default()
    }
}
