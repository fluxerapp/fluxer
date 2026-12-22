// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::OnceLock;

pub fn bot_user_agent() -> &'static str {
    static AGENT: OnceLock<String> = OnceLock::new();
    AGENT.get_or_init(|| user_agent_for(std::env::var("FLUXER_MARKETING_ENDPOINT").ok().as_deref()))
}

fn user_agent_for(origin: Option<&str>) -> String {
    match origin.map(str::trim).filter(|origin| !origin.is_empty()) {
        Some(origin) => format!(
            "Mozilla/5.0 (compatible; Fluxerbot/1.0; +{})",
            origin.trim_end_matches('/')
        ),
        None => "Mozilla/5.0 (compatible; Fluxerbot/1.0)".to_owned(),
    }
}
