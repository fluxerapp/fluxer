// SPDX-License-Identifier: AGPL-3.0-or-later

use std::io;

use crate::sfu::caps::VideoEncodeCeiling;
use crate::sfu::forward::channel_owners::{ChannelOwners, LifecycleFenceError};
use crate::sfu::forward::{
    ChannelGraph, ConnectToken, ConnectTokenDigest, VideoLayerAssignmentRequest,
};
use crate::sfu::qos::{QosClass, RoomQosPolicy, SessionContention};
use crate::sfu::session::{
    DeclaredSsrcs, SessionAdmission, SessionError, SessionKey, SessionPermissionUpdate,
    SessionPermissions, SessionQosUpdate, TrackSource, VIDEO_LAYERS_MAX, VideoLayerAssignment,
    screen_audio_ssrc,
};
use crate::sfu::session_table::ProvisionedSessionPermit;
use fluxer_voice_protocol::signalling::{VOICE_CONNECT_TOKEN_BYTES, VOICE_RTP_RID_BYTES_MAX};

use super::plane::WorkerResponse;
use super::proto::{self, AssignedStream, OfferedStream, Outbound, PinnedSsrcs, Request};
use super::request_completion::await_media_write_barriers;
use super::request_identity::{request_channel_key, request_session_key};
use super::request_routing::{lifecycle_fence_error, stale_session_error};

pub(super) async fn dispatch_add_session(
    owners: &ChannelOwners,
    sequence: u64,
    request: Request,
) -> WorkerResponse {
    let Request::AddSession {
        channel_id,
        user_id,
        session_id,
        generation,
        permissions_generation,
        permissions,
        streams,
        pinned,
    } = request
    else {
        unreachable!("add-session dispatcher received another request kind")
    };
    add_session(
        owners,
        sequence,
        AddSessionCommand {
            channel_id,
            user_id,
            session_id,
            generation,
            permissions_generation,
            permissions,
            streams,
            pinned,
        },
    )
    .await
}

pub(super) async fn dispatch_session_control_request(
    owners: &ChannelOwners,
    sequence: u64,
    request: Request,
) -> Outbound {
    match request {
        Request::RemoveSession {
            channel_id,
            user_id,
            session_id,
            generation,
        } => {
            remove_session(
                owners,
                SessionRemoval {
                    sequence,
                    channel_id,
                    user_id,
                    session_id,
                    generation,
                },
            )
            .await
        }
        request @ Request::DeclareSsrcs { .. } => declare_ssrcs(owners, request).await,
        request @ Request::SetSpeaking { .. } => set_speaking(owners, request).await,
        request @ Request::SetSessionPermissions { .. } => {
            set_session_permissions(owners, request).await
        }
        request @ Request::SetSessionQos { .. } => set_session_qos(owners, request).await,
        request @ Request::SetIngressHeadroom { .. } => set_ingress_headroom(owners, request).await,
        request @ Request::SetSessionContention { .. } => {
            set_session_contention(owners, request).await
        }
        request @ Request::SetSessionAudience { .. } => set_session_audience(owners, request).await,
        request @ Request::SetSessionReceiveBudget { .. } => {
            set_session_receive_budget(owners, request).await
        }
        request @ Request::SetCameraPaused { .. } => set_camera_paused(owners, request).await,
        request @ Request::SetRoomQos { .. } => set_room_qos(owners, request).await,
        request @ Request::SetChannelMesh { .. } => set_channel_mesh(owners, request).await,
        _ => unreachable!("session dispatcher received another request kind"),
    }
}

async fn declare_ssrcs(owners: &ChannelOwners, request: Request) -> Outbound {
    let Request::DeclareSsrcs {
        channel_id,
        user_id,
        session_id,
        audio,
        video,
        rtx,
        screen_audio,
        screen_video,
        generation,
        active_rids,
    } = request
    else {
        unreachable!("SSRC dispatcher received another request kind")
    };
    let key = request_session_key(user_id, session_id);
    let channel = request_channel_key(channel_id);
    let Some(graph) = owners.graph_for_channel(&channel) else {
        return stale_session_error();
    };
    let mut guard = graph.lock();
    if !guard.session_generation_matches(&channel, &key, generation) {
        return stale_session_error();
    }
    if guard.session_uses_sfu_ssrcs(&channel, &key) {
        guard.set_layers_active(&channel, &key, &active_rids);
        return Outbound::Ok;
    }
    let declared = DeclaredSsrcs {
        audio,
        video,
        rtx,
        screen_audio,
        screen_video,
    };
    if guard.declare_ssrcs(&channel, &key, declared).is_err() {
        return Outbound::Error {
            code: "ssrc_collision".into(),
        };
    }
    guard.set_layers_active(&channel, &key, &active_rids);
    Outbound::Ok
}

async fn set_speaking(owners: &ChannelOwners, request: Request) -> Outbound {
    let Request::SetSpeaking {
        channel_id,
        user_id,
        session_id,
        ssrc,
        active,
        priority,
        generation,
    } = request
    else {
        unreachable!("speaking dispatcher received another request kind")
    };
    let key = request_session_key(user_id, session_id);
    let channel = request_channel_key(channel_id);
    let Some(graph) = owners.graph_for_channel(&channel) else {
        return stale_session_error();
    };
    let mut guard = graph.lock();
    if !guard.session_generation_matches(&channel, &key, generation) {
        return stale_session_error();
    }
    if !guard.session_base_ssrc_matches(&channel, &key, ssrc) {
        return Outbound::Error {
            code: "invalid_ssrc".into(),
        };
    }
    guard.set_speaking(&channel, &key, active, priority);
    Outbound::Ok
}

async fn set_session_permissions(owners: &ChannelOwners, request: Request) -> Outbound {
    let Request::SetSessionPermissions {
        channel_id,
        user_id,
        session_id,
        session_generation,
        permissions_generation,
        permissions,
        dave_executed_at,
    } = request
    else {
        unreachable!("permissions dispatcher received another request kind")
    };
    let key = request_session_key(user_id, session_id);
    let channel = request_channel_key(channel_id);
    let Some(graph) = owners.graph_for_channel(&channel) else {
        return stale_session_error();
    };
    let (result, barriers) = {
        let mut guard = graph.lock();
        let result = guard.set_session_permissions(
            &channel,
            &key,
            SessionPermissionUpdate {
                session_generation,
                permissions_generation,
                permissions,
                dave_executed_at,
            },
        );
        let barriers = guard.take_teardown_barriers(&channel);
        (result, barriers)
    };
    await_media_write_barriers(barriers).await;
    session_permissions_result(result)
}

async fn set_session_qos(owners: &ChannelOwners, request: Request) -> Outbound {
    let Request::SetSessionQos {
        channel_id,
        user_id,
        session_id,
        generation,
        layers,
        audio,
        levels,
        grace_until,
        deny,
    } = request
    else {
        unreachable!("qos dispatcher received another request kind")
    };
    let key = request_session_key(user_id, session_id);
    let channel = request_channel_key(channel_id);
    let Some(graph) = owners.graph_for_channel(&channel) else {
        return stale_session_error();
    };
    let (mut guard, now) = graph.lock_now();
    if !guard.session_generation_matches(&channel, &key, generation) {
        return stale_session_error();
    }
    let update = SessionQosUpdate {
        layers,
        audio,
        levels,
        grace_until,
        deny,
    };
    if !guard.apply_session_qos(&channel, &key, update, now) {
        return stale_session_error();
    }
    Outbound::Ok
}

async fn set_session_contention(owners: &ChannelOwners, request: Request) -> Outbound {
    let Request::SetSessionContention {
        channel_id,
        user_id,
        session_id,
        generation,
        class,
        mode,
        egress_max_bps,
    } = request
    else {
        unreachable!("contention dispatcher received another request kind")
    };
    let key = request_session_key(user_id, session_id);
    let channel = request_channel_key(channel_id);
    let Some(graph) = owners.graph_for_channel(&channel) else {
        return stale_session_error();
    };
    let (mut guard, _) = graph.lock_now();
    if !guard.session_generation_matches(&channel, &key, generation) {
        return stale_session_error();
    }
    let contention = SessionContention {
        class: QosClass::clamped(class),
        mode: Some(mode),
        egress_max_bps,
    };
    if !guard.set_session_contention(&channel, &key, contention) {
        return stale_session_error();
    }
    Outbound::Ok
}

async fn set_session_audience(owners: &ChannelOwners, request: Request) -> Outbound {
    let Request::SetSessionAudience {
        channel_id,
        user_id,
        session_id,
        generation,
        audience,
    } = request
    else {
        unreachable!("audience dispatcher received another request kind")
    };
    let key = request_session_key(user_id, session_id);
    let channel = request_channel_key(channel_id);
    let Some(graph) = owners.graph_for_channel(&channel) else {
        return stale_session_error();
    };
    let (mut guard, _) = graph.lock_now();
    if !guard.session_generation_matches(&channel, &key, generation) {
        return stale_session_error();
    }
    if !guard.set_session_audience(&channel, &key, audience) {
        return stale_session_error();
    }
    Outbound::Ok
}

async fn set_session_receive_budget(owners: &ChannelOwners, request: Request) -> Outbound {
    let Request::SetSessionReceiveBudget {
        channel_id,
        user_id,
        session_id,
        generation,
        budget,
        sink_state,
    } = request
    else {
        unreachable!("receive budget dispatcher received another request kind")
    };
    let key = request_session_key(user_id, session_id);
    let channel = request_channel_key(channel_id);
    let Some(graph) = owners.graph_for_channel(&channel) else {
        return stale_session_error();
    };
    let (mut guard, _) = graph.lock_now();
    if !guard.session_generation_matches(&channel, &key, generation) {
        return stale_session_error();
    }
    if !guard.set_session_receive_budget(&channel, &key, budget, sink_state) {
        return stale_session_error();
    }
    Outbound::Ok
}

async fn set_camera_paused(owners: &ChannelOwners, request: Request) -> Outbound {
    let Request::SetCameraPaused {
        channel_id,
        user_id,
        session_id,
        generation,
        paused,
    } = request
    else {
        unreachable!("camera pause dispatcher received another request kind")
    };
    let key = request_session_key(user_id, session_id);
    let channel = request_channel_key(channel_id);
    let Some(graph) = owners.graph_for_channel(&channel) else {
        return stale_session_error();
    };
    let (mut guard, _) = graph.lock_now();
    if !guard.session_generation_matches(&channel, &key, generation) {
        return stale_session_error();
    }
    if !guard.set_camera_paused(&channel, &key, paused) {
        return stale_session_error();
    }
    Outbound::Ok
}

async fn set_room_qos(owners: &ChannelOwners, request: Request) -> Outbound {
    let Request::SetRoomQos {
        channel_id,
        mode,
        video_ceiling_bps,
        egress_budget_bps,
        ingress_budget_bps,
    } = request
    else {
        unreachable!("room qos dispatcher received another request kind")
    };
    let channel = request_channel_key(channel_id);
    let Some(graph) = owners.graph_for_channel(&channel) else {
        return Outbound::Error {
            code: "unknown_channel".into(),
        };
    };
    let (mut guard, _) = graph.lock_now();
    let policy = RoomQosPolicy {
        video_ceiling_bps,
        egress_budget_bps,
        ingress_budget_bps,
        mode: Some(mode),
    };
    if !guard.set_room_qos(&channel, policy) {
        return Outbound::Error {
            code: "unknown_channel".into(),
        };
    }
    Outbound::Ok
}

async fn set_channel_mesh(owners: &ChannelOwners, request: Request) -> Outbound {
    let Request::SetChannelMesh { channel_id, mesh } = request else {
        unreachable!("channel mesh dispatcher received another request kind")
    };
    let channel = request_channel_key(channel_id);
    let Some(graph) = owners.graph_for_channel(&channel) else {
        return Outbound::Error {
            code: "unknown_channel".into(),
        };
    };
    if !graph.lock().set_channel_mesh(&channel, mesh) {
        return Outbound::Error {
            code: "unknown_channel".into(),
        };
    }
    Outbound::Ok
}

async fn set_ingress_headroom(owners: &ChannelOwners, request: Request) -> Outbound {
    let Request::SetIngressHeadroom {
        channel_id,
        user_id,
        session_id,
        generation,
        source,
        ssrc,
        headroom_percent,
    } = request
    else {
        unreachable!("headroom dispatcher received another request kind")
    };
    let key = request_session_key(user_id, session_id);
    let channel = request_channel_key(channel_id);
    let Some(graph) = owners.graph_for_channel(&channel) else {
        return stale_session_error();
    };
    let (mut guard, now) = graph.lock_now();
    if !guard.session_generation_matches(&channel, &key, generation) {
        return stale_session_error();
    }
    let applied = guard.set_session_ingress_headroom(
        &channel,
        &key,
        source,
        ssrc,
        u64::from(headroom_percent),
        now,
    );
    if !applied {
        return Outbound::Error {
            code: "unknown_layer".into(),
        };
    }
    Outbound::Ok
}

fn session_permissions_result(result: Result<bool, SessionError>) -> Outbound {
    match result {
        Ok(_) => Outbound::Ok,
        Err(SessionError::StaleGeneration) => stale_session_error(),
        Err(SessionError::StalePermissionsGeneration) => Outbound::Error {
            code: "stale_permissions".into(),
        },
        Err(SessionError::PermissionsGenerationConflict) => Outbound::Error {
            code: "permissions_generation_conflict".into(),
        },
        Err(_) => Outbound::Error {
            code: "session_permissions_rejected".into(),
        },
    }
}

pub(super) struct AddSessionCommand {
    channel_id: u64,
    user_id: u64,
    session_id: String,
    generation: u64,
    permissions_generation: u64,
    permissions: SessionPermissions,
    streams: Vec<OfferedStream>,
    pinned: Option<Box<PinnedSsrcs>>,
}

enum SessionAddAdmission {
    Rejected(Outbound),
    Stale,
    Allocated {
        allocated: AllocatedSession,
        connect_token_digest: ConnectTokenDigest,
    },
}

pub(super) async fn add_session(
    owners: &ChannelOwners,
    sequence: u64,
    command: AddSessionCommand,
) -> WorkerResponse {
    let AddSessionCommand {
        channel_id,
        user_id,
        session_id,
        generation,
        permissions_generation,
        permissions,
        streams,
        pinned,
    } = command;
    let key = request_session_key(user_id, session_id);
    let channel_key = request_channel_key(channel_id);
    if let Err(error) = owners.session_add_permitted(&channel_key, &key, sequence, generation) {
        return reject_session_add(
            owners,
            &channel_key,
            &key,
            sequence,
            lifecycle_fence_error(error),
            owners.graph_for_channel(&channel_key).is_some(),
        );
    }
    let connect_token = match mint_connect_token() {
        Ok(token) => token,
        Err(err) => {
            tracing::error!(?err, "connect token generation failed");
            let channel_materialized = owners.graph_for_channel(&channel_key).is_some();
            return reject_session_add(
                owners,
                &channel_key,
                &key,
                sequence,
                Outbound::Error {
                    code: "entropy_unavailable".into(),
                },
                channel_materialized,
            );
        }
    };
    let (graph, reserved_capacity, graph_registered) =
        match owners.graph_for_session_add(&channel_key) {
            Ok(reservation) => reservation,
            Err(SessionError::CapacityExhausted) => {
                return reject_session_add(
                    owners,
                    &channel_key,
                    &key,
                    sequence,
                    session_allocation_error(SessionAllocationError::CapacityExhausted),
                    false,
                );
            }
            Err(_) => unreachable!("session graph admission only reserves bounded capacity"),
        };
    let (admission, barriers) = {
        let mut guard = graph.lock();
        let admission = match (SessionGraphAdmission {
            channel: &channel_key,
            key: &key,
            generation,
            permissions_generation,
            permissions,
            streams: &streams,
            pinned: pinned.as_deref(),
            reserved_capacity,
        }
        .admit(&mut guard))
        {
            Err(error) => SessionAddAdmission::Rejected(session_allocation_error(error)),
            Ok(_) if !owners.commit_session_add(&channel_key, &key, generation, sequence) => {
                let removed = guard.remove_session(&channel_key, &key);
                assert!(removed);
                SessionAddAdmission::Stale
            }
            Ok(allocated) => {
                if !graph_registered {
                    owners.register_session_graph(&channel_key, &graph);
                }
                let connect_token_digest = connect_token.digest();
                guard.register_quic_token(
                    connect_token_digest,
                    &channel_key,
                    key.clone(),
                    generation,
                );
                SessionAddAdmission::Allocated {
                    allocated,
                    connect_token_digest,
                }
            }
        };
        (admission, guard.take_teardown_barriers(&channel_key))
    };
    let (allocated, connect_token_digest) = match admission {
        SessionAddAdmission::Rejected(error) => {
            await_media_write_barriers(barriers).await;
            return reject_session_add(
                owners,
                &channel_key,
                &key,
                sequence,
                error,
                graph_registered,
            );
        }
        SessionAddAdmission::Stale => {
            owners.purge_token_session(&channel_key, &key);
            await_media_write_barriers(barriers).await;
            return reject_session_add(
                owners,
                &channel_key,
                &key,
                sequence,
                stale_session_error(),
                graph_registered,
            );
        }
        SessionAddAdmission::Allocated {
            allocated,
            connect_token_digest,
        } => (allocated, connect_token_digest),
    };
    await_media_write_barriers(barriers).await;
    owners.register_token_channel(connect_token_digest, &channel_key, &key);
    owners.mark_channel_active(&channel_key);
    WorkerResponse::SessionAllocated {
        ssrc: allocated.base_ssrc,
        connect_token,
        streams: allocated.streams,
    }
}

fn reject_session_add(
    owners: &ChannelOwners,
    channel: &str,
    key: &SessionKey,
    sequence: u64,
    outbound: Outbound,
    channel_materialized: bool,
) -> WorkerResponse {
    owners.rollback_session_add(channel, key, sequence);
    WorkerResponse::SessionRejected {
        outbound,
        channel_materialized,
    }
}

enum SessionAllocationError {
    CapacityExhausted,
    SsrcExhausted,
    SsrcTaken,
    Rejected,
}

struct SessionGraphAdmission<'a> {
    channel: &'a str,
    key: &'a SessionKey,
    generation: u64,
    permissions_generation: u64,
    permissions: SessionPermissions,
    streams: &'a [OfferedStream],
    pinned: Option<&'a PinnedSsrcs>,
    reserved_capacity: Option<ProvisionedSessionPermit>,
}

struct AllocatedSession {
    base_ssrc: u32,
    streams: Vec<AssignedStream>,
}

struct OfferedStreamPlan {
    assigned: Vec<AssignedStream>,
    camera_layers: Vec<VideoLayerAssignment>,
    screen_layers: Vec<VideoLayerAssignment>,
}

impl SessionGraphAdmission<'_> {
    fn admit(self, graph: &mut ChannelGraph) -> Result<AllocatedSession, SessionAllocationError> {
        let (channel, key) = (self.channel, self.key);
        let held = self.pinned.is_some_and(|pinned| {
            let layers: Vec<(u32, u32)> = pinned
                .layers
                .iter()
                .map(|layer| (layer.ssrc, layer.rtx_ssrc))
                .collect();
            graph.hold_remote_for_arrival(channel, key, pinned.audio, &layers)
        });
        if self.pinned.is_some() && !held {
            graph.supersede_remote_publisher(channel, key);
        }
        let admitted = self.admit_session(graph);
        if admitted.is_err() {
            if held {
                graph.release_held_remote(channel, key);
            } else {
                graph.restore_shadowed_remote(channel, key);
            }
        }
        admitted
    }

    fn admit_session(
        self,
        graph: &mut ChannelGraph,
    ) -> Result<AllocatedSession, SessionAllocationError> {
        let base_ssrc = match self.pinned {
            Some(pinned) => pinned_base_ssrc(graph, pinned.audio)?,
            None => allocate_ssrc(graph).ok_or(SessionAllocationError::SsrcExhausted)?,
        };
        let screen_audio = screen_audio_ssrc(base_ssrc);
        let stream_plan = plan_offered_streams(
            graph,
            self.streams,
            graph.video_encode_ceiling(),
            base_ssrc,
            self.pinned,
        )?;
        let stream_ssrcs: Vec<u32> = std::iter::once(screen_audio)
            .chain(
                stream_plan
                    .assigned
                    .iter()
                    .flat_map(|stream| [stream.ssrc, stream.rtx_ssrc]),
            )
            .collect();
        if !graph.try_claim_ssrcs(self.channel, &stream_ssrcs) {
            return Err(SessionAllocationError::Rejected);
        }
        let admission = SessionAdmission {
            key: self.key.clone(),
            generation: self.generation,
            permissions_generation: self.permissions_generation,
            permissions: self.permissions,
            base_ssrc,
        };
        match graph.add_session_with_generation(self.channel, admission, self.reserved_capacity) {
            Ok(()) => {}
            Err(SessionError::CapacityExhausted) => {
                graph.release_claimed_ssrcs(self.channel, &stream_ssrcs);
                return Err(SessionAllocationError::CapacityExhausted);
            }
            Err(_) => {
                graph.release_claimed_ssrcs(self.channel, &stream_ssrcs);
                return Err(SessionAllocationError::Rejected);
            }
        }
        graph
            .declare_ssrcs(
                self.channel,
                self.key,
                DeclaredSsrcs {
                    audio: base_ssrc,
                    screen_audio,
                    ..DeclaredSsrcs::default()
                },
            )
            .expect("claimed screen audio SSRC must be declarable");
        graph.hold_screen_audio_claim(self.channel, self.key);
        let streams = apply_offered_stream_plan(graph, self.channel, self.key, stream_plan);
        if let Some(downlink_bps) = self.pinned.and_then(|pinned| pinned.downlink_bps) {
            graph.seed_downlink(self.channel, self.key, downlink_bps, crate::clock::now());
        }
        Ok(AllocatedSession { base_ssrc, streams })
    }
}

fn session_allocation_error(error: SessionAllocationError) -> Outbound {
    let code = match error {
        SessionAllocationError::CapacityExhausted => "session_capacity_exhausted",
        SessionAllocationError::SsrcExhausted => "ssrc_exhausted",
        SessionAllocationError::SsrcTaken => "ssrc_taken",
        SessionAllocationError::Rejected => "session_rejected",
    };
    Outbound::Error { code: code.into() }
}

struct OfferedStreamAllocation<'a> {
    graph: &'a ChannelGraph,
    stream: &'a OfferedStream,
    source: TrackSource,
    ceiling: VideoEncodeCeiling,
    source_layers: &'a [VideoLayerAssignment],
    reserved_ssrcs: &'a mut Vec<u32>,
    pinned: Option<&'a PinnedSsrcs>,
}

struct AllocatedOfferedStream {
    assigned: AssignedStream,
    layer: VideoLayerAssignment,
}

fn plan_offered_streams(
    graph: &ChannelGraph,
    streams: &[OfferedStream],
    ceiling: VideoEncodeCeiling,
    base_ssrc: u32,
    pinned: Option<&PinnedSsrcs>,
) -> Result<OfferedStreamPlan, SessionAllocationError> {
    let mut assigned = Vec::with_capacity(streams.len());
    let mut camera_layers = Vec::new();
    let mut screen_layers = Vec::new();
    let reserved_capacity = streams
        .len()
        .checked_mul(2)
        .and_then(|count| count.checked_add(2))
        .ok_or(SessionAllocationError::Rejected)?;
    let mut reserved_ssrcs = Vec::with_capacity(reserved_capacity);
    reserved_ssrcs.push(base_ssrc);
    reserved_ssrcs.push(screen_audio_ssrc(base_ssrc));
    for stream in streams {
        let source = offered_stream_source(stream);
        let source_layers = match source {
            TrackSource::Camera => &mut camera_layers,
            TrackSource::ScreenVideo => &mut screen_layers,
            TrackSource::Mic | TrackSource::ScreenAudio | TrackSource::Rtx => {
                unreachable!("offered video stream resolved to a non-video source")
            }
        };
        let allocated = allocate_offered_stream(OfferedStreamAllocation {
            graph,
            stream,
            source,
            ceiling,
            source_layers,
            reserved_ssrcs: &mut reserved_ssrcs,
            pinned,
        })
        .map_err(|()| SessionAllocationError::Rejected)?;
        source_layers.push(allocated.layer);
        assigned.push(allocated.assigned);
    }
    assert_eq!(assigned.len(), streams.len());
    assert_eq!(reserved_ssrcs.len(), reserved_capacity);
    Ok(OfferedStreamPlan {
        assigned,
        camera_layers,
        screen_layers,
    })
}

fn apply_offered_stream_plan(
    graph: &mut ChannelGraph,
    channel: &str,
    key: &SessionKey,
    plan: OfferedStreamPlan,
) -> Vec<AssignedStream> {
    let OfferedStreamPlan {
        assigned,
        camera_layers,
        screen_layers,
    } = plan;
    let now = crate::clock::now();
    for (source, assignments) in [
        (TrackSource::Camera, camera_layers),
        (TrackSource::ScreenVideo, screen_layers),
    ] {
        if assignments.is_empty() {
            continue;
        }
        graph
            .assign_video_layers(VideoLayerAssignmentRequest {
                channel,
                key,
                source,
                assignments,
                now,
            })
            .expect("preflighted offered stream assignment must remain valid");
    }
    assigned
}

fn allocate_offered_stream(
    request: OfferedStreamAllocation<'_>,
) -> Result<AllocatedOfferedStream, ()> {
    let OfferedStreamAllocation {
        graph,
        stream,
        source,
        ceiling,
        source_layers,
        reserved_ssrcs,
        pinned,
    } = request;
    if stream.rid.is_empty() {
        return Err(());
    }
    if stream.rid.len() > VOICE_RTP_RID_BYTES_MAX {
        return Err(());
    }
    if source_layers.len() >= VIDEO_LAYERS_MAX {
        return Err(());
    }
    if source_layers
        .iter()
        .any(|layer| layer.rid.as_ref() == stream.rid)
    {
        return Err(());
    }
    if stream.max_bitrate_bps == 0 {
        return Err(());
    }
    if stream.max_framerate == 0 {
        return Err(());
    }
    let quality = u8::try_from(stream.quality).map_err(|_| ())?;
    if quality == 0 {
        return Err(());
    }
    let (ssrc, rtx_ssrc) = match pinned {
        Some(pinned) => pinned_layer_ssrcs(graph, pinned, stream, reserved_ssrcs)?,
        None => {
            let ssrc = allocate_stream_ssrc(graph, reserved_ssrcs).ok_or(())?;
            (
                ssrc,
                allocate_rtx_ssrc(graph, ssrc, reserved_ssrcs).ok_or(())?,
            )
        }
    };
    assert!(ssrc != 0);
    assert!(rtx_ssrc != 0);
    assert_ne!(ssrc, rtx_ssrc);
    let ceiling = ceiling.for_source(source);
    let max_bitrate_bps = stream.max_bitrate_bps.min(ceiling.bitrate_bps);
    let max_framerate = stream.max_framerate.min(ceiling.framerate);
    let layer = VideoLayerAssignment {
        rid: stream.rid.as_str().into(),
        ssrc,
        rtx_ssrc,
        quality,
        active: stream.active,
        max_bitrate_bps,
        max_framerate,
    };
    let assigned = AssignedStream {
        stream_type: stream.stream_type,
        rid: stream.rid.clone(),
        quality: stream.quality,
        active: stream.active,
        ssrc,
        rtx_ssrc,
        max_bitrate_bps,
        max_framerate,
    };
    Ok(AllocatedOfferedStream { assigned, layer })
}

fn offered_stream_source(stream: &OfferedStream) -> TrackSource {
    match stream.stream_type {
        proto::StreamType::Video => TrackSource::Camera,
        proto::StreamType::Screen => TrackSource::ScreenVideo,
    }
}

pub(super) fn allocate_stream_ssrc(
    graph: &ChannelGraph,
    reserved_ssrcs: &mut Vec<u32>,
) -> Option<u32> {
    for _ in 0..(1u32 << 20) {
        let candidate = next_random_ssrc()?;
        if reserved_ssrcs.contains(&candidate) {
            continue;
        }
        if graph.channel_for_ssrc(candidate).is_some() {
            continue;
        }
        reserved_ssrcs.push(candidate);
        return Some(candidate);
    }
    None
}

pub(super) fn allocate_rtx_ssrc(
    graph: &ChannelGraph,
    primary: u32,
    reserved_ssrcs: &mut Vec<u32>,
) -> Option<u32> {
    let candidate = primary.wrapping_add(1);
    if candidate == 0 {
        return allocate_stream_ssrc(graph, reserved_ssrcs);
    }
    if candidate == primary {
        return allocate_stream_ssrc(graph, reserved_ssrcs);
    }
    if reserved_ssrcs.contains(&candidate) {
        return allocate_stream_ssrc(graph, reserved_ssrcs);
    }
    if graph.channel_for_ssrc(candidate).is_some() {
        return allocate_stream_ssrc(graph, reserved_ssrcs);
    }
    reserved_ssrcs.push(candidate);
    Some(candidate)
}

pub(super) struct SessionRemoval {
    sequence: u64,
    channel_id: u64,
    user_id: u64,
    session_id: String,
    generation: u64,
}

pub(super) fn session_removal_enforcement_error(
    retirement_result: Result<(), LifecycleFenceError>,
    channel_result: Result<(), LifecycleFenceError>,
) -> Option<LifecycleFenceError> {
    if let Err(error) = retirement_result {
        return Some(error);
    }
    match channel_result {
        Err(LifecycleFenceError::Stale) => Some(LifecycleFenceError::Stale),
        Err(LifecycleFenceError::CapacityExhausted) => Some(LifecycleFenceError::CapacityExhausted),
        Err(LifecycleFenceError::Retired) | Ok(()) => None,
    }
}

pub(super) async fn remove_session(owners: &ChannelOwners, removal: SessionRemoval) -> Outbound {
    let SessionRemoval {
        sequence,
        channel_id,
        user_id,
        session_id,
        generation,
    } = removal;
    let key = request_session_key(user_id, session_id);
    let channel_key = request_channel_key(channel_id);
    let channel_result = owners.channel_command_permitted(&channel_key, sequence);
    if channel_result == Err(LifecycleFenceError::Stale) {
        return lifecycle_fence_error(LifecycleFenceError::Stale);
    }
    let retirement_result = owners.retire_session(&channel_key, &key, generation);
    if let Err(error) = retirement_result {
        return lifecycle_fence_error(error);
    }
    let enforcement_error = session_removal_enforcement_error(retirement_result, channel_result);
    let Some(graph) = owners.graph_for_channel(&channel_key) else {
        if let Some(error) = enforcement_error {
            return lifecycle_fence_error(error);
        }
        return Outbound::ChannelEmpty { channel_id };
    };
    let (removed, barriers, channel_empty) = {
        let mut guard = graph.lock();
        let removed = guard.remove_session_through_generation(&channel_key, &key, generation);
        let barriers = guard.take_teardown_barriers(&channel_key);
        (removed, barriers, guard.channel_is_empty(&channel_key))
    };
    if removed {
        owners.purge_token_session(&channel_key, &key);
    }
    await_media_write_barriers(barriers).await;
    if let Some(error) = enforcement_error {
        return lifecycle_fence_error(error);
    }
    if channel_empty {
        owners.mark_channel_empty(&channel_key);
        return Outbound::ChannelEmpty { channel_id };
    }
    Outbound::Ok
}

pub(super) fn allocate_ssrc(graph: &ChannelGraph) -> Option<u32> {
    for _ in 0..(1u32 << 20) {
        let candidate = next_random_ssrc()?;
        if graph.channel_for_ssrc(candidate).is_none()
            && graph
                .channel_for_ssrc(screen_audio_ssrc(candidate))
                .is_none()
        {
            return Some(candidate);
        }
    }
    None
}

fn pinned_base_ssrc(graph: &ChannelGraph, audio: u32) -> Result<u32, SessionAllocationError> {
    if audio == 0 || audio & 1 == 0 {
        return Err(SessionAllocationError::Rejected);
    }
    if graph.channel_for_ssrc(audio).is_some()
        || graph.channel_for_ssrc(screen_audio_ssrc(audio)).is_some()
    {
        return Err(SessionAllocationError::SsrcTaken);
    }
    Ok(audio)
}

fn pinned_layer_ssrcs(
    graph: &ChannelGraph,
    pinned: &PinnedSsrcs,
    stream: &OfferedStream,
    reserved_ssrcs: &mut Vec<u32>,
) -> Result<(u32, u32), ()> {
    let layer = pinned
        .layers
        .iter()
        .find(|layer| layer.stream_type == stream.stream_type && layer.rid == stream.rid)
        .ok_or(())?;
    for ssrc in [layer.ssrc, layer.rtx_ssrc] {
        if ssrc == 0 || reserved_ssrcs.contains(&ssrc) || graph.channel_for_ssrc(ssrc).is_some() {
            return Err(());
        }
    }
    if layer.ssrc == layer.rtx_ssrc {
        return Err(());
    }
    reserved_ssrcs.push(layer.ssrc);
    reserved_ssrcs.push(layer.rtx_ssrc);
    Ok((layer.ssrc, layer.rtx_ssrc))
}

pub(super) fn next_random_ssrc() -> Option<u32> {
    let mut buf = [0u8; 4];
    if crate::entropy::fill(&mut buf).is_err() {
        return None;
    }
    Some(u32::from_be_bytes(buf) | 1)
}

pub(super) fn mint_connect_token() -> io::Result<ConnectToken> {
    let mut buf = vec![0u8; VOICE_CONNECT_TOKEN_BYTES];
    crate::entropy::fill(&mut buf).map_err(io::Error::other)?;
    assert_eq!(buf.len(), VOICE_CONNECT_TOKEN_BYTES);
    if buf.iter().all(|byte| *byte == 0) {
        return Err(io::Error::new(
            io::ErrorKind::InvalidData,
            "connect token was all zeros",
        ));
    }
    Ok(ConnectToken::new(buf))
}
