// SPDX-License-Identifier: AGPL-3.0-or-later

use serde::{Deserialize, Deserializer, Serialize};

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct ListJobsResponse {
    pub jobs: Vec<serde_json::Value>,
    pub next_cursor: Option<serde_json::Value>,
    #[serde(default)]
    pub cursor: Option<serde_json::Value>,
    pub has_more: Option<bool>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct GetJobResponse {
    pub job: serde_json::Value,
    pub ledger: Option<Vec<serde_json::Value>>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct CancelJobResponse {
    pub cancelled: bool,
}

#[derive(Clone, Debug, Deserialize)]
pub struct TagStyleJob {
    pub job_id: String,
    pub task_type: String,
    pub status: String,
    #[serde(deserialize_with = "whole_number")]
    pub progress_current: Option<u64>,
    #[serde(deserialize_with = "whole_number")]
    pub progress_total: Option<u64>,
    pub result: Option<String>,
    #[serde(default)]
    pub cancel_requested: bool,
}

fn whole_number<'de, D: Deserializer<'de>>(deserializer: D) -> Result<Option<u64>, D::Error> {
    Ok(Option::<f64>::deserialize(deserializer)?.map(|value| value as u64))
}

impl TagStyleJob {
    pub fn is_active(&self) -> bool {
        !self.cancel_requested && self.is_queued_or_running()
    }

    pub fn is_stopping(&self) -> bool {
        self.cancel_requested && self.is_queued_or_running()
    }

    fn is_queued_or_running(&self) -> bool {
        matches!(self.status.as_str(), "queued" | "running")
    }

    pub fn preview(&self) -> Option<TagStylePreview> {
        if self.status != "succeeded" {
            return None;
        }
        serde_json::from_str(self.result.as_deref()?).ok()
    }

    pub fn migration_result(&self) -> Option<TagStyleMigrationResult> {
        if self.status != "succeeded" {
            return None;
        }
        serde_json::from_str(self.result.as_deref()?).ok()
    }
}

#[derive(Clone, Debug, Deserialize)]
pub struct TagStyleMigrationResult {
    #[serde(default)]
    pub finished: bool,
    #[serde(default)]
    pub failed: u64,
    #[serde(default)]
    pub failed_user_ids: Vec<String>,
}

#[derive(Clone, Debug, Deserialize)]
pub struct TagStylePreview {
    pub to: super::TagStyle,
    pub checked: u64,
    pub to_change: u64,
    #[serde(default)]
    pub keepers: u64,
    #[serde(default)]
    pub renamed: u64,
    #[serde(default)]
    pub shared_names: u64,
    #[serde(default)]
    pub largest_group: u64,
    #[serde(default)]
    pub deleted_renamed: u64,
    #[serde(default)]
    pub samples: Vec<TagStyleSample>,
}

#[derive(Clone, Debug, Deserialize)]
pub struct TagStyleSample {
    pub user_id: String,
    pub from: String,
    pub to: Option<String>,
}
