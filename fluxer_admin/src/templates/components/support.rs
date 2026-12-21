// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::acl;

pub struct SupportOrigin<'a> {
    pub user_id: &'a str,
    pub report_id: Option<&'a str>,
    pub message: Option<(&'a str, &'a str)>,
}

pub fn can_offer_support(admin_acls: &[String]) -> bool {
    acl::has_permission(admin_acls, acl::SUPPORT_RESOURCES_SEND)
}

pub fn support_href(base: &str, origin: &SupportOrigin<'_>) -> String {
    let mut params = Vec::new();
    if let Some(report_id) = origin.report_id {
        params.push(format!("report={}", urlencoding::encode(report_id)));
    }
    if let Some((channel_id, message_id)) = origin.message {
        params.push(format!(
            "message={}",
            urlencoding::encode(&format!("{channel_id}/{message_id}"))
        ));
    }
    let path = format!(
        "{base}/users/{}/support",
        urlencoding::encode(origin.user_id)
    );
    if params.is_empty() {
        path
    } else {
        format!("{path}?{}", params.join("&"))
    }
}
