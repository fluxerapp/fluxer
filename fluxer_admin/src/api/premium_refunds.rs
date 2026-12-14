// SPDX-License-Identifier: AGPL-3.0-or-later

use reqwest::Method;
use serde::{Deserialize, Serialize};

use super::client::{AdminApiClient, ApiResult};

const ZERO_DECIMAL_CURRENCIES: [&str; 16] = [
    "BIF", "CLP", "DJF", "GNF", "JPY", "KMF", "KRW", "MGA", "PYG", "RWF", "UGX", "VND", "VUV",
    "XAF", "XOF", "XPF",
];

#[derive(Debug, Deserialize)]
pub struct PremiumRefundEligibility {
    pub eligible: bool,
    pub reason: Option<String>,
    pub invoice_amount_paid_cents: Option<i64>,
    pub currency: Option<String>,
    pub paid_at: Option<String>,
    pub refund_window_expires_at: Option<String>,
    pub cooldown_expires_at: Option<String>,
    pub cancels_subscription: bool,
    pub provider: Option<String>,
}

#[derive(Debug, Deserialize)]
pub struct PremiumRefundResult {
    pub refunded_amount_cents: Option<i64>,
    pub currency: Option<String>,
    pub status: String,
}

#[derive(Serialize)]
struct PremiumRefundRequest<'a> {
    reason: &'a str,
}

impl AdminApiClient {
    pub async fn get_premium_refund_eligibility(
        &self,
        user_id: &str,
    ) -> ApiResult<PremiumRefundEligibility> {
        self.get(
            &format!(
                "/admin/users/{}/premium/refund-eligibility",
                urlencoding::encode(user_id)
            ),
            None,
        )
        .await
    }

    pub async fn refund_latest_premium_purchase(
        &self,
        user_id: &str,
        reason: &str,
    ) -> ApiResult<PremiumRefundResult> {
        self.send(
            Method::POST,
            &format!(
                "/admin/users/{}/premium/refund-latest",
                urlencoding::encode(user_id)
            ),
            Some(&PremiumRefundRequest { reason }),
            Some(reason),
        )
        .await
    }
}

pub fn format_minor_amount(amount: i64, currency: &str) -> String {
    let code = currency.to_ascii_uppercase();
    if ZERO_DECIMAL_CURRENCIES.contains(&code.as_str()) {
        return format!("{amount} {code}");
    }
    let sign = if amount < 0 { "-" } else { "" };
    let absolute = amount.unsigned_abs();
    format!("{sign}{}.{:02} {code}", absolute / 100, absolute % 100)
}
