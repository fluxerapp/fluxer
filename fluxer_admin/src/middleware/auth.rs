// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::{
    api::types::{AdminUser, AdminUserMeResponse, PremiumBranding},
    middleware::{flash, htmx},
    session::{self, Session},
    state::AppState,
};
use axum::{
    extract::{Request, State},
    http::Method,
    middleware::Next,
    response::{IntoResponse, Redirect, Response},
};

#[derive(Clone, Debug)]
pub struct AuthContext {
    pub session: Session,
    pub admin_user: Option<AdminUser>,
    pub pending_registration_count: Option<u32>,
    pub api_keys_enabled: bool,
    pub branding: Option<PremiumBranding>,
}

impl AuthContext {
    pub fn acls(&self) -> &[String] {
        self.admin_user
            .as_ref()
            .map_or(&[], |user| user.acls.as_slice())
    }

    pub fn discovery_enabled(&self) -> bool {
        self.branding
            .as_ref()
            .is_none_or(|branding| branding.discovery_enabled)
    }
}

pub async fn require_auth(
    State(state): State<AppState>,
    mut request: Request,
    next: Next,
) -> Response {
    let config = state.config();
    let session = extract_session(&request, config);
    let Some(session) = session else {
        let entry = if config.sso.as_ref().is_some_and(|sso| sso.only) {
            "sso/start"
        } else if config.sso.is_some() {
            "login"
        } else {
            "auth/start"
        };
        let mut response = Redirect::to(&format!("{}/{entry}", config.base_path)).into_response();
        remember_return_to(&mut response, &request, config);
        return response;
    };
    let (admin_user, pending_registration_count, api_keys_enabled) =
        match fetch_admin_user(state.http_client(), config, &session).await {
            AdminFetchResult::Unauthorized => {
                let login_url = format!("{}/login", config.base_path);
                let mut response = clear_session_and_redirect(&login_url, config);
                remember_return_to(&mut response, &request, config);
                return response;
            }
            AdminFetchResult::Ok(me) => (
                Some(me.user),
                me.pending_registration_count,
                me.api_keys_enabled.unwrap_or(true),
            ),
            AdminFetchResult::None => (None, None, false),
        };
    request.extensions_mut().insert(AuthContext {
        session,
        admin_user,
        pending_registration_count,
        api_keys_enabled,
        branding: state.self_hosted_branding().await,
    });

    let had_flash = flash::extract_flash(&request, config.secure_cookies());
    if let Some(ref fd) = had_flash {
        request.extensions_mut().insert(fd.clone());
    }

    let mut response = next.run(request).await;

    if had_flash.is_some() {
        flash::clear_flash_cookie(&mut response, config.secure_cookies());
    }

    response
}

fn remember_return_to(
    response: &mut Response,
    request: &Request,
    config: &crate::config::AdminConfig,
) {
    if request.method() != Method::GET || htmx::is_htmx_request(request.headers()) {
        return;
    }
    let path_and_query = request
        .uri()
        .path_and_query()
        .map_or("/", |path_and_query| path_and_query.as_str());
    let target = format!("{}{path_and_query}", config.base_path);
    if session::is_safe_return_to(&target, config) {
        session::append_cookie(response, &session::return_to_cookie(&target, config));
    }
}

fn clear_session_and_redirect(url: &str, config: &crate::config::AdminConfig) -> Response {
    let mut response = Redirect::to(url).into_response();
    session::append_cookies(
        &mut response,
        &session::clear_cookie_values(session::SESSION_COOKIE_NAME, config),
    );
    response
}

fn extract_session(request: &Request, config: &crate::config::AdminConfig) -> Option<Session> {
    let cookie_header = request
        .headers()
        .get(axum::http::header::COOKIE)?
        .to_str()
        .ok()?;
    let prefix = format!(
        "{}=",
        session::cookie_name(session::SESSION_COOKIE_NAME, config.secure_cookies())
    );
    for pair in cookie_header.split(';') {
        let pair = pair.trim();
        if let Some(value) = pair.strip_prefix(&prefix) {
            return session::parse_session(value.trim(), config);
        }
    }
    None
}

enum AdminFetchResult {
    Ok(Box<AdminUserMeResponse>),
    Unauthorized,
    None,
}

async fn fetch_admin_user(
    http_client: &reqwest::Client,
    config: &crate::config::AdminConfig,
    session: &Session,
) -> AdminFetchResult {
    let url = format!("{}/admin/users/@me", config.api_endpoint);
    let response =
        match crate::api::client::with_proxy_client_ip_header(http_client.get(&url), config)
            .header("Authorization", format!("Bearer {}", session.access_token))
            .send()
            .await
        {
            Ok(r) => r,
            Err(_) => return AdminFetchResult::None,
        };
    if response.status() == reqwest::StatusCode::UNAUTHORIZED {
        return AdminFetchResult::Unauthorized;
    }
    if !response.status().is_success() {
        return AdminFetchResult::None;
    }
    match response.json::<AdminUserMeResponse>().await {
        Ok(me) => AdminFetchResult::Ok(Box::new(me)),
        Err(_) => AdminFetchResult::None,
    }
}
