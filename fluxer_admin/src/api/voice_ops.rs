// SPDX-License-Identifier: AGPL-3.0-or-later

use reqwest::Method;

use crate::api::generated::types as generated_types;

use super::client::{AdminApiClient, ApiResult};
use super::types::{
    OpsAutobalance, OpsCanary, OpsEvacuate, OpsJobEnvelope, OpsJobResult, OpsJobRooms, OpsJobs,
    OpsMoves, OpsNodeEnvelope, OpsNodes, OpsPaceLimits, OpsPinEnvelope, OpsPins, OpsWeights,
};
use super::voice::validate_against;

const VOICE_OPS_BASE: &str = "/admin/voice/ops";

fn encoded(value: &str) -> String {
    urlencoding::encode(value).into_owned()
}

impl AdminApiClient {
    pub async fn list_voice_ops_nodes(&self) -> ApiResult<OpsNodes> {
        self.get(&format!("{VOICE_OPS_BASE}/nodes"), None).await
    }

    pub async fn update_voice_ops_node(
        &self,
        server_id: &str,
        body: &serde_json::Value,
        audit_log_reason: &str,
    ) -> ApiResult<OpsNodeEnvelope> {
        validate_against::<generated_types::AdminVoiceOpsNodePatchRequest>(body)?;
        self.send(
            Method::PATCH,
            &format!("{VOICE_OPS_BASE}/nodes/{}", encoded(server_id)),
            Some(body),
            Some(audit_log_reason),
        )
        .await
    }

    pub async fn drain_voice_ops_node(
        &self,
        server_id: &str,
        body: &serde_json::Value,
        audit_log_reason: &str,
    ) -> ApiResult<OpsJobResult> {
        validate_against::<generated_types::AdminVoiceOpsDrainRequest>(body)?;
        self.send(
            Method::POST,
            &format!("{VOICE_OPS_BASE}/nodes/{}/drain", encoded(server_id)),
            Some(body),
            Some(audit_log_reason),
        )
        .await
    }

    pub async fn evacuate_voice_ops_node(
        &self,
        server_id: &str,
        audit_log_reason: &str,
    ) -> ApiResult<OpsEvacuate> {
        self.send(
            Method::POST,
            &format!("{VOICE_OPS_BASE}/nodes/{}/evacuate", encoded(server_id)),
            None::<&serde_json::Value>,
            Some(audit_log_reason),
        )
        .await
    }

    pub async fn put_voice_ops_moves(
        &self,
        body: &serde_json::Value,
        audit_log_reason: &str,
    ) -> ApiResult<OpsMoves> {
        validate_against::<generated_types::AdminVoiceOpsMovesRequest>(body)?;
        self.send(
            Method::PUT,
            &format!("{VOICE_OPS_BASE}/moves"),
            Some(body),
            Some(audit_log_reason),
        )
        .await
    }

    pub async fn undrain_voice_ops_node(
        &self,
        server_id: &str,
        body: &serde_json::Value,
        audit_log_reason: &str,
    ) -> ApiResult<OpsJobResult> {
        validate_against::<generated_types::AdminVoiceOpsUndrainRequest>(body)?;
        self.send(
            Method::POST,
            &format!("{VOICE_OPS_BASE}/nodes/{}/undrain", encoded(server_id)),
            Some(body),
            Some(audit_log_reason),
        )
        .await
    }

    pub async fn create_voice_ops_job(
        &self,
        body: &serde_json::Value,
        audit_log_reason: &str,
    ) -> ApiResult<OpsJobResult> {
        validate_against::<generated_types::AdminVoiceOpsJobCreateRequest>(body)?;
        self.send(
            Method::POST,
            &format!("{VOICE_OPS_BASE}/jobs"),
            Some(body),
            Some(audit_log_reason),
        )
        .await
    }

    pub async fn list_voice_ops_jobs(&self, filters: &[(&str, String)]) -> ApiResult<OpsJobs> {
        let query: Vec<(&str, &str)> = filters
            .iter()
            .filter(|(_, value)| !value.is_empty())
            .map(|(key, value)| (*key, value.as_str()))
            .collect();
        self.get(&format!("{VOICE_OPS_BASE}/jobs"), Some(query.as_slice()))
            .await
    }

    pub async fn get_voice_ops_job(&self, job_id: &str) -> ApiResult<OpsJobEnvelope> {
        self.get(&format!("{VOICE_OPS_BASE}/jobs/{}", encoded(job_id)), None)
            .await
    }

    pub async fn list_voice_ops_job_rooms(&self, job_id: &str) -> ApiResult<OpsJobRooms> {
        self.get(
            &format!("{VOICE_OPS_BASE}/jobs/{}/rooms", encoded(job_id)),
            None,
        )
        .await
    }

    pub async fn control_voice_ops_job(
        &self,
        job_id: &str,
        action: &str,
        body: &serde_json::Value,
        audit_log_reason: &str,
    ) -> ApiResult<serde_json::Value> {
        match action {
            "cancel" => validate_against::<generated_types::AdminVoiceOpsCancelRequest>(body)?,
            "revert" => validate_against::<generated_types::AdminVoiceOpsRevertRequest>(body)?,
            _ => {}
        }
        self.send(
            Method::POST,
            &format!("{VOICE_OPS_BASE}/jobs/{}/{action}", encoded(job_id)),
            Some(body),
            Some(audit_log_reason),
        )
        .await
    }

    pub async fn list_voice_ops_pins(&self) -> ApiResult<OpsPins> {
        self.get(&format!("{VOICE_OPS_BASE}/pins"), None).await
    }

    pub async fn create_voice_ops_pin(
        &self,
        body: &serde_json::Value,
        audit_log_reason: &str,
    ) -> ApiResult<OpsPinEnvelope> {
        validate_against::<generated_types::AdminVoiceOpsPinCreateRequest>(body)?;
        self.send(
            Method::POST,
            &format!("{VOICE_OPS_BASE}/pins"),
            Some(body),
            Some(audit_log_reason),
        )
        .await
    }

    pub async fn update_voice_ops_pin(
        &self,
        rule_id: &str,
        body: &serde_json::Value,
        audit_log_reason: &str,
    ) -> ApiResult<OpsPinEnvelope> {
        validate_against::<generated_types::AdminVoiceOpsPinUpdateRequest>(body)?;
        self.send(
            Method::PATCH,
            &format!("{VOICE_OPS_BASE}/pins/{}", encoded(rule_id)),
            Some(body),
            Some(audit_log_reason),
        )
        .await
    }

    pub async fn delete_voice_ops_pin(
        &self,
        rule_id: &str,
        version: i64,
        audit_log_reason: &str,
    ) -> ApiResult<OpsPinEnvelope> {
        self.send(
            Method::DELETE,
            &format!(
                "{VOICE_OPS_BASE}/pins/{}?version={version}",
                encoded(rule_id)
            ),
            None::<&serde_json::Value>,
            Some(audit_log_reason),
        )
        .await
    }

    pub async fn put_voice_ops_weights(
        &self,
        body: &serde_json::Value,
        audit_log_reason: &str,
    ) -> ApiResult<OpsWeights> {
        validate_against::<generated_types::AdminVoiceOpsWeightsRequest>(body)?;
        self.send(
            Method::PUT,
            &format!("{VOICE_OPS_BASE}/placement/weights"),
            Some(body),
            Some(audit_log_reason),
        )
        .await
    }

    pub async fn get_voice_ops_canary(&self) -> ApiResult<OpsCanary> {
        self.get(&format!("{VOICE_OPS_BASE}/canary"), None).await
    }

    pub async fn put_voice_ops_canary(
        &self,
        body: &serde_json::Value,
        audit_log_reason: &str,
    ) -> ApiResult<OpsCanary> {
        validate_against::<generated_types::AdminVoiceOpsCanaryRequest>(body)?;
        self.send(
            Method::PUT,
            &format!("{VOICE_OPS_BASE}/canary"),
            Some(body),
            Some(audit_log_reason),
        )
        .await
    }

    pub async fn end_voice_ops_canary(
        &self,
        action: &str,
        audit_log_reason: &str,
    ) -> ApiResult<OpsCanary> {
        self.send(
            Method::POST,
            &format!("{VOICE_OPS_BASE}/canary/{action}"),
            None::<&serde_json::Value>,
            Some(audit_log_reason),
        )
        .await
    }

    pub async fn get_voice_ops_autobalance(&self) -> ApiResult<OpsAutobalance> {
        self.get(&format!("{VOICE_OPS_BASE}/autobalance"), None)
            .await
    }

    pub async fn put_voice_ops_autobalance(
        &self,
        body: &serde_json::Value,
        audit_log_reason: &str,
    ) -> ApiResult<OpsAutobalance> {
        validate_against::<generated_types::AdminVoiceOpsAutobalanceRequest>(body)?;
        self.send(
            Method::PUT,
            &format!("{VOICE_OPS_BASE}/autobalance"),
            Some(body),
            Some(audit_log_reason),
        )
        .await
    }

    pub async fn put_voice_ops_pace_limits(
        &self,
        body: &serde_json::Value,
        audit_log_reason: &str,
    ) -> ApiResult<OpsPaceLimits> {
        validate_against::<generated_types::AdminVoiceOpsPaceLimitsRequest>(body)?;
        self.send(
            Method::PUT,
            &format!("{VOICE_OPS_BASE}/pace-limits"),
            Some(body),
            Some(audit_log_reason),
        )
        .await
    }
}
