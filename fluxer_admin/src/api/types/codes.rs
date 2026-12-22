// SPDX-License-Identifier: AGPL-3.0-or-later

use serde::{Deserialize, Serialize};

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct CodesResponse {
    pub codes: Vec<String>,
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct AdminGiftCodeResponse {
    pub code: String,
    pub state: String,
    pub revoked: bool,
    pub duration_type: String,
    pub duration_quantity: i64,
    pub created_by_user_id: String,
    pub created_at: String,
    pub stripe_payment_intent_id: Option<String>,
    pub link_only: bool,
    pub has_link: bool,
    pub link_created_at: Option<String>,
    pub link_expires_at: Option<String>,
    pub recipient_user_id: Option<String>,
    pub recipient_guild_id: Option<String>,
    pub non_premium_only: bool,
    pub redeemed_by_user_id: Option<String>,
    pub redeemed_at: Option<String>,
    pub redeemed_geoip_country_code: Option<String>,
    pub redeemed_billing_country_code: Option<String>,
}
