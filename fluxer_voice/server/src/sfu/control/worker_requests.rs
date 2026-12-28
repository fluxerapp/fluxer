// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::sfu::forward::channel_owners::{ChannelOwners, LifecycleFenceError};
use crate::sfu::forward::ensure_publisher_sink_maintenance_pump;
use crate::sfu::task_ownership::TaskOwner;

use super::codec_requests::dispatch_codec_control_request;
use super::plane::WorkerResponse;
use super::proto::{Outbound, Request};
use super::request_identity::request_channel_key;
use super::request_routing::{lifecycle_fence_error, request_channel_id};
use super::session_requests::{dispatch_add_session, dispatch_session_control_request};
use super::sink_requests::dispatch_sink_control_request;

pub(crate) async fn dispatch_worker_request(
    owners: &ChannelOwners,
    tasks: &mut TaskOwner,
    sequence: u64,
    request: Request,
) -> WorkerResponse {
    match request {
        request @ Request::AddSession { channel_id, .. } => {
            let channel = request_channel_key(channel_id);
            let response = dispatch_add_session(owners, sequence, request).await;
            if let Some(graph) = owners.graph_for_channel(&channel) {
                ensure_publisher_sink_maintenance_pump(tasks, graph);
            }
            response
        }
        other => {
            let provisions_channel = matches!(other, Request::CreateChannel { .. });
            let outbound = dispatch_worker_control_request(owners, tasks, sequence, other).await;
            if provisions_channel {
                if matches!(outbound, Outbound::Ok) {
                    return WorkerResponse::ChannelProvisioned(outbound);
                }
                return WorkerResponse::ChannelRejected(outbound);
            }
            outbound.into()
        }
    }
}

async fn dispatch_worker_control_request(
    owners: &ChannelOwners,
    tasks: &mut TaskOwner,
    sequence: u64,
    request: Request,
) -> Outbound {
    if let Err(error) = control_request_permitted(owners, sequence, &request) {
        return lifecycle_fence_error(error);
    }
    let maintenance_channel = maintenance_channel(&request);
    let outbound = dispatch_worker_operation(owners, sequence, request).await;
    maintain_publisher_sinks(owners, tasks, maintenance_channel);
    outbound
}

fn control_request_permitted(
    owners: &ChannelOwners,
    sequence: u64,
    request: &Request,
) -> Result<(), LifecycleFenceError> {
    let channel_id = match request {
        Request::CreateChannel { .. }
        | Request::DestroyChannel { .. }
        | Request::RemoveSession { .. }
        | Request::Stats => return Ok(()),
        _ => request_channel_id(request)
            .expect("channel-scoped worker control request has a channel id"),
    };
    let channel = request_channel_key(channel_id);
    owners.channel_command_permitted(&channel, sequence)
}

fn maintenance_channel(request: &Request) -> Option<String> {
    match request {
        Request::RemoveSession { channel_id, .. }
        | Request::SetSessionPermissions { channel_id, .. }
        | Request::StreamPublisherSinkWants { channel_id, .. } => {
            Some(request_channel_key(*channel_id))
        }
        _ => None,
    }
}

async fn dispatch_worker_operation(
    owners: &ChannelOwners,
    sequence: u64,
    request: Request,
) -> Outbound {
    match request {
        Request::CreateChannel { channel_id } => create_channel(owners, sequence, channel_id).await,
        Request::DestroyChannel { channel_id } => {
            destroy_channel(owners, sequence, channel_id).await
        }
        Request::AddSession { .. } => {
            unreachable!("session allocation is dispatched through its owned response boundary")
        }
        request @ (Request::RemoveSession { .. }
        | Request::DeclareSsrcs { .. }
        | Request::SetSpeaking { .. }
        | Request::SetSessionPermissions { .. }
        | Request::SetSessionQos { .. }
        | Request::SetSessionContention { .. }
        | Request::SetSessionAudience { .. }
        | Request::SetSessionReceiveBudget { .. }
        | Request::SetCameraPaused { .. }
        | Request::SetRoomQos { .. }
        | Request::SetChannelMesh { .. }
        | Request::SetIngressHeadroom { .. }) => {
            dispatch_session_control_request(owners, sequence, request).await
        }
        request @ (Request::SetCodecs { .. } | Request::SetCodecStates { .. }) => {
            dispatch_codec_control_request(owners, request).await
        }
        request @ Request::StreamPublisherSinkWants { .. } => {
            dispatch_sink_control_request(owners, request).await
        }
        Request::Stats => Outbound::Error {
            code: "stats_not_channel_scoped".into(),
        },
    }
}

async fn create_channel(owners: &ChannelOwners, sequence: u64, channel_id: u64) -> Outbound {
    let channel = request_channel_key(channel_id);
    if let Err(error) = owners.observe_channel_create(&channel, sequence) {
        return lifecycle_fence_error(error);
    }
    owners
        .graph_for_channel_or_create(&channel)
        .lock()
        .create_channel(&channel);
    if !owners.commit_channel_active(&channel, sequence) {
        return lifecycle_fence_error(LifecycleFenceError::Stale);
    }
    Outbound::Ok
}

async fn destroy_channel(owners: &ChannelOwners, sequence: u64, channel_id: u64) -> Outbound {
    let channel = request_channel_key(channel_id);
    let fence_result = owners.observe_channel_destroy(&channel, sequence);
    if matches!(
        fence_result,
        Err(LifecycleFenceError::Stale | LifecycleFenceError::CapacityExhausted)
    ) {
        return lifecycle_fence_error(fence_result.expect_err("matched lifecycle error"));
    }
    owners.destroy_channel(&channel).await;
    if !owners.commit_channel_destroy(&channel, sequence) {
        return lifecycle_fence_error(LifecycleFenceError::Stale);
    }
    match fence_result {
        Ok(()) => Outbound::ChannelEmpty { channel_id },
        Err(error) => lifecycle_fence_error(error),
    }
}

fn maintain_publisher_sinks(
    owners: &ChannelOwners,
    tasks: &mut TaskOwner,
    channel: Option<String>,
) {
    let Some(channel) = channel else {
        return;
    };
    let Some(graph) = owners.graph_for_channel(&channel) else {
        return;
    };
    ensure_publisher_sink_maintenance_pump(tasks, graph);
}
