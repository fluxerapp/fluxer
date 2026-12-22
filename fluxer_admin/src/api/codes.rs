// SPDX-License-Identifier: AGPL-3.0-or-later

use reqwest::Method;

use super::client::{AdminApiClient, ApiResult};
use super::types::{AdminGiftCodeResponse, CodesResponse};

pub const GIFT_DURATION_TYPES: [&str; 5] = ["days", "weeks", "months", "years", "lifetime"];

impl AdminApiClient {
    pub async fn generate_gift_codes(
        &self,
        count: u32,
        duration_type: &str,
        duration_quantity: u32,
    ) -> ApiResult<CodesResponse> {
        let body = serde_json::json!({
            "count": count,
            "duration_type": duration_type,
            "duration_quantity": duration_quantity,
        });
        self.send(Method::POST, "/admin/gift-codes", Some(&body), None)
            .await
    }

    pub async fn get_gift_code(&self, code: &str) -> ApiResult<AdminGiftCodeResponse> {
        self.send::<_, ()>(
            Method::GET,
            &format!("/admin/gift-codes/{code}"),
            None,
            None,
        )
        .await
    }

    pub async fn stop_gift_code_link(&self, code: &str) -> ApiResult<AdminGiftCodeResponse> {
        self.send::<_, ()>(
            Method::DELETE,
            &format!("/admin/gift-codes/{code}/link"),
            None,
            None,
        )
        .await
    }
}

pub fn normalise_gift_code_input(input: &str) -> Option<String> {
    let code = input
        .trim()
        .trim_end_matches('/')
        .rsplit('/')
        .next()?
        .trim();
    (!code.is_empty() && code.len() <= 64 && code.chars().all(|c| c.is_ascii_alphanumeric()))
        .then(|| code.to_owned())
}
