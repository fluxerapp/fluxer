// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::sfu::api::STALE_SESSION_CODE;
use crate::sfu::forward::channel_owners::LifecycleFenceError;
use crate::sfu::worker::WorkerHandle;
use fluxer_voice_protocol::signalling::VOICE_MEDIA_CAPABILITIES_SUPPORTED;

use super::lifecycle::ControlSessionRetirementKey;
use super::plane::{
    AssignedChannelWorker, ChannelAssignmentError, ChannelProvisioningOutcome, ControlMetrics,
    ControlPlane, WorkerResponse,
};
use super::proto::{Outbound, Request};

pub(super) fn lifecycle_fence_error(error: LifecycleFenceError) -> Outbound {
    let code = match error {
        LifecycleFenceError::CapacityExhausted => "lifecycle_capacity_exhausted",
        LifecycleFenceError::Retired => "channel_retired",
        LifecycleFenceError::Stale => "stale_lifecycle_command",
    };
    Outbound::Error { code: code.into() }
}

pub(super) fn stale_session_error() -> Outbound {
    Outbound::Error {
        code: STALE_SESSION_CODE.into(),
    }
}

struct AddedSession {
    key: ControlSessionRetirementKey,
    generation: u64,
}

impl AddedSession {
    fn from_request(request: &Request) -> Option<Self> {
        let Request::AddSession {
            channel_id,
            user_id,
            session_id,
            generation,
            ..
        } = request
        else {
            return None;
        };
        Some(Self {
            key: ControlSessionRetirementKey::new(*channel_id, *user_id, session_id.clone()),
            generation: *generation,
        })
    }
}

struct WorkerRequestCompletion<'a> {
    plane: &'a ControlPlane,
    worker: WorkerHandle,
    assignment_incarnation: u64,
    provisioning: bool,
    channel_id: u64,
    sequence: u64,
    retire_empty_channel: bool,
    added_session: Option<AddedSession>,
    activated_channel: Option<u64>,
}

impl WorkerRequestCompletion<'_> {
    async fn complete(self, response: WorkerResponse) -> Outbound {
        if self.provisioning {
            self.plane
                .finish_channel_provisioning(
                    self.channel_id,
                    self.assignment_incarnation,
                    self.sequence,
                    worker_response_provisioning_outcome(&response),
                )
                .await;
        }
        if worker_response_definitely_rejected(&response) {
            self.rollback_lifecycle_reservation();
        }
        match response {
            WorkerResponse::Outbound(Outbound::ChannelEmpty { channel_id }) => {
                self.complete_empty_channel(channel_id).await
            }
            WorkerResponse::SessionAllocated {
                ssrc,
                connect_token,
                streams,
            } => {
                if let Some(added_session) = &self.added_session {
                    let committed = self.plane.commit_session_add(
                        &added_session.key,
                        added_session.generation,
                        self.sequence,
                    );
                    if !committed {
                        return stale_session_error();
                    }
                }
                Outbound::SessionAdded {
                    ssrc,
                    connect_token,
                    streams,
                    quic_port: self.plane.quic_port(),
                    quic_tls_authentication: self.plane.advertised_quic_tls_authentication(),
                    media_capabilities: VOICE_MEDIA_CAPABILITIES_SUPPORTED,
                }
            }
            WorkerResponse::SessionRejected { outbound, .. } => outbound,
            WorkerResponse::ChannelProvisioned(outbound) => {
                let channel_id = self
                    .activated_channel
                    .expect("channel provisioning response belongs to create channel");
                if !self.plane.commit_channel_active(channel_id, self.sequence) {
                    return lifecycle_fence_error(LifecycleFenceError::Stale);
                }
                outbound
            }
            WorkerResponse::ChannelRejected(outbound) => outbound,
            WorkerResponse::CommandRejected(outbound)
            | WorkerResponse::CommandOutcomeUnknown(outbound) => outbound,
            WorkerResponse::Outbound(other) => other,
        }
    }

    fn rollback_lifecycle_reservation(&self) {
        if let Some(added_session) = &self.added_session {
            self.plane
                .rollback_session_add(&added_session.key, self.sequence);
        }
        if let Some(channel_id) = self.activated_channel {
            self.plane
                .rollback_channel_activation(channel_id, self.sequence);
        }
    }

    async fn complete_empty_channel(self, channel_id: u64) -> Outbound {
        if self.retire_empty_channel {
            let destroy_request = Request::DestroyChannel { channel_id };
            let destroy_fence = self
                .plane
                .observe_request_lifecycle(self.sequence, &destroy_request);
            if matches!(
                destroy_fence,
                Err(LifecycleFenceError::Stale | LifecycleFenceError::CapacityExhausted)
            ) {
                return lifecycle_fence_error(destroy_fence.expect_err("matched lifecycle error"));
            }
            let destroy_response = self.worker.dispatch(self.sequence, destroy_request).await;
            if let Err(error) = destroy_fence {
                return lifecycle_fence_error(error);
            }
            match destroy_response {
                WorkerResponse::Outbound(Outbound::ChannelEmpty {
                    channel_id: destroyed_channel_id,
                }) if destroyed_channel_id == channel_id => {}
                WorkerResponse::Outbound(other) => return other,
                WorkerResponse::SessionAllocated { .. } => {
                    unreachable!("destroy channel cannot allocate a session")
                }
                WorkerResponse::SessionRejected { .. } => {
                    unreachable!("destroy channel cannot reject session admission")
                }
                WorkerResponse::ChannelProvisioned(_) | WorkerResponse::ChannelRejected(_) => {
                    unreachable!("destroy channel cannot provision a channel")
                }
                WorkerResponse::CommandRejected(outbound)
                | WorkerResponse::CommandOutcomeUnknown(outbound) => return outbound,
            }
        }
        if !self.plane.commit_channel_destroy(channel_id, self.sequence) {
            return lifecycle_fence_error(LifecycleFenceError::Stale);
        }
        if !self
            .plane
            .retire_channel_assignment(channel_id, self.assignment_incarnation, self.sequence)
            .await
        {
            return lifecycle_fence_error(LifecycleFenceError::Stale);
        }
        self.worker
            .emit_control_event(Outbound::ChannelEmpty { channel_id })
            .await;
        Outbound::Ok
    }
}

pub(super) async fn route(plane: &ControlPlane, sequence: u64, request: Request) -> Outbound {
    if matches!(request, Request::Stats) {
        let ControlMetrics { node, workers } = plane.metrics().await;
        return Outbound::Stats {
            node: Box::new(node),
            workers,
        };
    }
    if let Err(error) = plane.observe_request_lifecycle(sequence, &request) {
        return lifecycle_fence_error(error);
    }
    let added_session = AddedSession::from_request(&request);
    let Some(channel_id) = request_channel_id(&request) else {
        return Outbound::Error {
            code: "missing_channel".into(),
        };
    };
    let assignment = match resolve_request_worker(plane, channel_id, sequence, &request).await {
        Ok(assignment) => assignment,
        Err(response) => {
            rollback_request_lifecycle(plane, sequence, &request);
            if let Request::DestroyChannel { channel_id } = &request
                && matches!(response, Outbound::Ok)
                && !plane.commit_channel_destroy(*channel_id, sequence)
            {
                return lifecycle_fence_error(LifecycleFenceError::Stale);
            }
            return response;
        }
    };
    let lifecycle_recheck = if assignment.provisioning {
        plane.observe_request_lifecycle(sequence, &request)
    } else {
        Ok(())
    };
    if let Err(error) = lifecycle_recheck {
        if assignment.provisioning {
            plane
                .finish_channel_provisioning(
                    channel_id,
                    assignment.incarnation,
                    sequence,
                    ChannelProvisioningOutcome::Rejected,
                )
                .await;
        }
        rollback_request_lifecycle(plane, sequence, &request);
        return lifecycle_fence_error(error);
    }
    let retire_empty_channel = !matches!(request, Request::DestroyChannel { .. });
    let activated_channel = match &request {
        Request::CreateChannel { channel_id } => Some(*channel_id),
        _ => None,
    };
    let response = assignment.worker.dispatch(sequence, request).await;
    WorkerRequestCompletion {
        plane,
        worker: assignment.worker,
        assignment_incarnation: assignment.incarnation,
        provisioning: assignment.provisioning,
        channel_id,
        sequence,
        retire_empty_channel,
        added_session,
        activated_channel,
    }
    .complete(response)
    .await
}

async fn resolve_request_worker(
    plane: &ControlPlane,
    channel_id: u64,
    sequence: u64,
    request: &Request,
) -> Result<AssignedChannelWorker, Outbound> {
    if matches!(
        request,
        Request::CreateChannel { .. } | Request::AddSession { .. }
    ) {
        return plane
            .worker_for_channel(channel_id, sequence)
            .await
            .map_err(channel_assignment_error);
    }
    plane
        .assigned_worker_for_channel(channel_id)
        .await
        .ok_or_else(|| response_for_unassigned_channel(request))
}

fn worker_response_provisioning_outcome(response: &WorkerResponse) -> ChannelProvisioningOutcome {
    match response {
        WorkerResponse::SessionRejected {
            channel_materialized,
            ..
        } => {
            if *channel_materialized {
                return ChannelProvisioningOutcome::Materialized;
            }
            ChannelProvisioningOutcome::Rejected
        }
        WorkerResponse::CommandRejected(_) | WorkerResponse::ChannelRejected(_) => {
            ChannelProvisioningOutcome::Rejected
        }
        WorkerResponse::CommandOutcomeUnknown(_) => ChannelProvisioningOutcome::Unknown,
        WorkerResponse::Outbound(_)
        | WorkerResponse::ChannelProvisioned(_)
        | WorkerResponse::SessionAllocated { .. } => ChannelProvisioningOutcome::Materialized,
    }
}

fn worker_response_definitely_rejected(response: &WorkerResponse) -> bool {
    matches!(
        response,
        WorkerResponse::ChannelRejected(_)
            | WorkerResponse::CommandRejected(_)
            | WorkerResponse::SessionRejected { .. }
    )
}

fn rollback_request_lifecycle(plane: &ControlPlane, sequence: u64, request: &Request) {
    match request {
        Request::AddSession {
            channel_id,
            user_id,
            session_id,
            ..
        } => plane.rollback_session_add(
            &ControlSessionRetirementKey::new(*channel_id, *user_id, session_id.clone()),
            sequence,
        ),
        Request::CreateChannel { channel_id } => {
            plane.rollback_channel_activation(*channel_id, sequence);
        }
        _ => {}
    }
}

fn channel_assignment_error(error: ChannelAssignmentError) -> Outbound {
    match error {
        ChannelAssignmentError::CapacityExhausted => Outbound::Error {
            code: "channel_capacity_exhausted".into(),
        },
    }
}

fn response_for_unassigned_channel(request: &Request) -> Outbound {
    match request {
        Request::DestroyChannel { .. } | Request::RemoveSession { .. } => Outbound::Ok,
        Request::SetCodecs { .. } => Outbound::Error {
            code: "missing_session".into(),
        },
        Request::CreateChannel { .. } | Request::AddSession { .. } | Request::Stats => {
            unreachable!("creating and unscoped requests are handled before assignment lookup")
        }
        _ => stale_session_error(),
    }
}

pub(super) fn request_channel_id(request: &Request) -> Option<u64> {
    let channel_id = match request {
        Request::CreateChannel { channel_id } | Request::DestroyChannel { channel_id } => {
            channel_id
        }
        Request::AddSession { channel_id, .. }
        | Request::RemoveSession { channel_id, .. }
        | Request::DeclareSsrcs { channel_id, .. }
        | Request::SetSpeaking { channel_id, .. }
        | Request::SetCodecs { channel_id, .. }
        | Request::SetCodecStates { channel_id, .. }
        | Request::SetSessionPermissions { channel_id, .. }
        | Request::SetSessionQos { channel_id, .. }
        | Request::SetSessionContention { channel_id, .. }
        | Request::SetSessionAudience { channel_id, .. }
        | Request::SetSessionReceiveBudget { channel_id, .. }
        | Request::SetCameraPaused { channel_id, .. }
        | Request::SetRoomQos { channel_id, .. }
        | Request::SetChannelMesh { channel_id, .. }
        | Request::SetIngressHeadroom { channel_id, .. }
        | Request::StreamPublisherSinkWants { channel_id, .. } => channel_id,
        Request::Stats => return None,
    };
    Some(*channel_id)
}

pub(crate) fn request_kind(request: &Request) -> &'static str {
    match request {
        Request::CreateChannel { .. } => "create_channel",
        Request::DestroyChannel { .. } => "destroy_channel",
        Request::AddSession { .. } => "add_session",
        Request::RemoveSession { .. } => "remove_session",
        Request::DeclareSsrcs { .. } => "declare_ssrcs",
        Request::SetSpeaking { .. } => "set_speaking",
        Request::SetCodecs { .. } => "set_codecs",
        Request::SetCodecStates { .. } => "set_codec_states",
        Request::SetSessionPermissions { .. } => "set_session_permissions",
        Request::SetSessionQos { .. } => "set_session_qos",
        Request::SetSessionContention { .. } => "set_session_contention",
        Request::SetSessionAudience { .. } => "set_session_audience",
        Request::SetSessionReceiveBudget { .. } => "set_session_receive_budget",
        Request::SetCameraPaused { .. } => "set_camera_paused",
        Request::SetRoomQos { .. } => "set_room_qos",
        Request::SetChannelMesh { .. } => "set_channel_mesh",
        Request::SetIngressHeadroom { .. } => "set_ingress_headroom",
        Request::StreamPublisherSinkWants { .. } => "stream_publisher_sink_wants",
        Request::Stats => "stats",
    }
}

pub(crate) fn outbound_kind(outbound: &Outbound) -> &'static str {
    match outbound {
        Outbound::Ok => "ok",
        Outbound::Error { .. } => "error",
        Outbound::SessionAdded { .. } => "session_added",
        Outbound::Stats { .. } => "stats",
        Outbound::IngressAbuse { .. } => "ingress_abuse",
        Outbound::MediaDisconnected { .. } => "media_disconnected",
        Outbound::MediaConnected { .. } => "media_connected",
        Outbound::ChannelEmpty { .. } => "channel_empty",
        Outbound::PublisherLayerWants { .. } => "publisher_layer_wants",
        Outbound::MediaSinkState { .. } => "media_sink_state",
    }
}
