// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::{
    api::{
        bans::{IP_BLOCK_EXEMPT_EMAIL_LIST, PROFILE_SUBSTRING_LIST},
        client::{AdminApiClient, ApiError},
        types::FlashMessage,
    },
    middleware::{auth::AuthContext, csrf, htmx},
    state::AppState,
    templates,
};
use axum::{
    Form, Router,
    extract::{FromRequest, Query, Request, State},
    http::HeaderMap,
    response::{Html, IntoResponse, Response},
    routing::get,
};
use serde::Deserialize;

use super::ActionQuery;
use super::bans_actions::{
    BanFormData, custom_flash, execute_ban, extract_value, flash_response, render_inline_flash,
    to_flash,
};

pub fn router() -> Router<AppState> {
    Router::new()
        .route("/ip-bans", get(ip_bans).post(ip_bans_post))
        .route("/email-bans", get(email_bans).post(email_bans_post))
        .route("/phrase-bans", get(phrase_bans).post(phrase_bans_post))
        .route("/url-bans", get(url_bans).post(url_bans_post))
        .route(
            "/url-domain-bans",
            get(url_domain_bans).post(url_domain_bans_post),
        )
        .route(
            "/file-sha-bans",
            get(file_sha_bans).post(file_sha_bans_post),
        )
        .route(
            "/avatar-hash-bans",
            get(avatar_hash_bans).post(avatar_hash_bans_post),
        )
        .route(
            "/profile-substring-bans",
            get(profile_substring_bans).post(profile_substring_bans_post),
        )
        .route(
            templates::pages::ip_block_exemptions::ROUTE,
            get(ip_block_exemptions).post(ip_block_exemptions_post),
        )
}

async fn render_ban_page(
    state: &AppState,
    auth: &AuthContext,
    key: &str,
    csrf_token: String,
) -> Response {
    let config = state.config();
    let ban_cfg = match templates::pages::bans::get_ban_config(key) {
        Some(c) => c,
        None => return axum::http::StatusCode::NOT_FOUND.into_response(),
    };
    let username_sign_in = email_bans_on_username_instance(state, auth, key).await;
    let markup = templates::pages::bans::bans_page(
        config,
        auth,
        ban_cfg,
        None,
        &csrf_token,
        username_sign_in,
    );
    Html(markup.into_string()).into_response()
}

async fn email_bans_on_username_instance(state: &AppState, auth: &AuthContext, key: &str) -> bool {
    key == "email-bans"
        && state
            .account_identity(&AdminApiClient::new(
                state.http_client(),
                state.config(),
                &auth.session,
            ))
            .await
            .is_username()
}

macro_rules! ban_get {
    ($name:ident, $key:expr) => {
        async fn $name(
            State(state): State<AppState>,
            auth: axum::Extension<AuthContext>,
            request: Request,
        ) -> Response {
            let csrf_token = csrf::get_csrf_token(&request);
            render_ban_page(&state, &auth.0, $key, csrf_token).await
        }
    };
}

ban_get!(ip_bans, "ip-bans");
ban_get!(email_bans, "email-bans");
ban_get!(phrase_bans, "phrase-bans");
ban_get!(url_bans, "url-bans");
ban_get!(file_sha_bans, "file-sha-bans");
ban_get!(avatar_hash_bans, "avatar-hash-bans");

async fn generic_ban_post(
    state: &AppState,
    auth: &AuthContext,
    headers: &HeaderMap,
    ban_key: &str,
    action: &str,
    form: &BanFormData,
    csrf_token: &str,
) -> Response {
    let config = state.config();
    let client = AdminApiClient::new(state.http_client(), config, &auth.session);
    let ban_cfg = match templates::pages::bans::get_ban_config(ban_key) {
        Some(c) => c,
        None => return axum::http::StatusCode::NOT_FOUND.into_response(),
    };
    let value = extract_value(form, ban_cfg.input_name);
    let is_htmx = htmx::is_htmx_request(headers);
    let (level, msg) = execute_ban(&client, ban_key, action, &value, form).await;
    let username_sign_in = !is_htmx && email_bans_on_username_instance(state, auth, ban_key).await;
    flash_response(
        config,
        auth,
        is_htmx,
        level,
        &msg,
        ban_cfg,
        csrf_token,
        username_sign_in,
    )
}

macro_rules! ban_post {
    ($name:ident, $key:expr) => {
        async fn $name(
            State(state): State<AppState>,
            headers: HeaderMap,
            auth: axum::Extension<AuthContext>,
            request: Request,
        ) -> Response {
            let csrf_token = csrf::get_csrf_token(&request);
            let Query(aq): Query<ActionQuery> =
                Query::try_from_uri(request.uri()).unwrap_or(Query(ActionQuery { action: None }));
            let action = aq.action.as_deref().unwrap_or("");
            let form: BanFormData = match Form::from_request(request, &state).await {
                Ok(Form(f)) => f,
                Err(_) => {
                    let is_htmx = htmx::is_htmx_request(&headers);
                    let username_sign_in =
                        !is_htmx && email_bans_on_username_instance(&state, &auth.0, $key).await;
                    return flash_response(
                        state.config(),
                        &auth.0,
                        is_htmx,
                        "error",
                        "Invalid form data",
                        templates::pages::bans::get_ban_config($key).unwrap(),
                        &csrf_token,
                        username_sign_in,
                    );
                }
            };
            generic_ban_post(&state, &auth.0, &headers, $key, action, &form, &csrf_token).await
        }
    };
}

ban_post!(ip_bans_post, "ip-bans");
ban_post!(email_bans_post, "email-bans");
ban_post!(phrase_bans_post, "phrase-bans");
ban_post!(url_bans_post, "url-bans");
ban_post!(file_sha_bans_post, "file-sha-bans");
ban_post!(avatar_hash_bans_post, "avatar-hash-bans");

#[derive(Deserialize)]
struct UrlDomainListQuery {
    after: Option<String>,
}

async fn render_url_domain_page(
    state: &AppState,
    auth: &AuthContext,
    flash: Option<&FlashMessage>,
    csrf_token: &str,
    after: Option<&str>,
) -> Response {
    let config = state.config();
    let client = AdminApiClient::new(state.http_client(), config, &auth.session);
    let entries = match client.list_url_domain_entries(after).await {
        Ok(page) => Some(page),
        Err(error) => {
            tracing::warn!(%error, "admin API request failed: list URL domain blocklist");
            None
        }
    };
    let markup = templates::pages::url_domain_bans::url_domain_bans_page(
        config,
        auth,
        flash,
        csrf_token,
        entries.as_ref(),
    );
    Html(markup.into_string()).into_response()
}

fn ban_url_domain_error(domain: &str, error: &ApiError) -> String {
    match error {
        ApiError::Http { status: 400, .. } => {
            format!("Failed to ban {domain}: not a valid domain, or the pattern is too broad")
        }
        _ => format!("Failed to ban {domain}"),
    }
}

async fn url_domain_bans(
    State(state): State<AppState>,
    auth: axum::Extension<AuthContext>,
    request: Request,
) -> Response {
    let csrf_token = csrf::get_csrf_token(&request);
    let Query(query): Query<UrlDomainListQuery> =
        Query::try_from_uri(request.uri()).unwrap_or(Query(UrlDomainListQuery { after: None }));
    let after = query.after.as_deref().filter(|value| !value.is_empty());
    render_url_domain_page(&state, &auth.0, None, &csrf_token, after).await
}

async fn url_domain_bans_post(
    State(state): State<AppState>,
    headers: HeaderMap,
    auth: axum::Extension<AuthContext>,
    request: Request,
) -> Response {
    let config = state.config();
    let csrf_token = csrf::get_csrf_token(&request);
    let Query(aq): Query<ActionQuery> =
        Query::try_from_uri(request.uri()).unwrap_or(Query(ActionQuery { action: None }));
    let form: BanFormData = match Form::from_request(request, &state).await {
        Ok(Form(f)) => f,
        Err(_) => return render_inline_flash("error", "Invalid form data"),
    };
    let is_htmx = htmx::is_htmx_request(&headers);
    let client = AdminApiClient::new(state.http_client(), config, &auth.0.session);
    let domain = form.domain.as_deref().unwrap_or("").trim().to_owned();
    if domain.is_empty() {
        return render_inline_flash("error", "Domain is required");
    }
    let action = aq.action.as_deref().unwrap_or("");
    let (level, msg) = match action {
        "ban" => {
            let m_sub = form.match_subdomains.as_deref() == Some("true");
            match client
                .ban_url_domain(&domain, m_sub, form.audit_log_reason.as_deref())
                .await
            {
                Ok(()) => ("success", format!("{domain} banned successfully")),
                Err(error) => {
                    tracing::warn!(%error, domain, "admin API request failed: ban URL domain");
                    ("error", ban_url_domain_error(&domain, &error))
                }
            }
        }
        "unban" => match client
            .delete_blocklist_entry(
                "url-domain",
                &domain,
                None,
                form.audit_log_reason.as_deref(),
            )
            .await
        {
            Ok(()) => ("success", format!("{domain} unbanned")),
            Err(error) => {
                tracing::warn!(%error, domain, "admin API request failed: unban URL domain");
                ("error", format!("Failed to unban {domain}"))
            }
        },
        "check" => match client
            .check_blocklist_entry("url-domain", &domain, None)
            .await
        {
            Ok(r) if r.banned => ("info", format!("{domain} is blocked")),
            Ok(_) => ("info", format!("{domain} is NOT blocked")),
            Err(error) => {
                tracing::warn!(%error, domain, "admin API request failed: check URL domain ban");
                ("error", "Error checking ban status".into())
            }
        },
        _ => ("error", "Unknown action".into()),
    };
    if is_htmx {
        return render_inline_flash(level, &msg);
    }
    let flash = to_flash(level, &msg);
    render_url_domain_page(&state, &auth.0, Some(&flash), &csrf_token, None).await
}

async fn profile_substring_bans(
    State(state): State<AppState>,
    auth: axum::Extension<AuthContext>,
    request: Request,
) -> Response {
    let config = state.config();
    let csrf_token = csrf::get_csrf_token(&request);
    let markup = templates::pages::profile_substring_bans::profile_substring_bans_page(
        config,
        &auth.0,
        None,
        &csrf_token,
    );
    Html(markup.into_string()).into_response()
}

async fn profile_substring_bans_post(
    State(state): State<AppState>,
    headers: HeaderMap,
    auth: axum::Extension<AuthContext>,
    request: Request,
) -> Response {
    let config = state.config();
    let csrf_token = csrf::get_csrf_token(&request);
    let Query(aq): Query<ActionQuery> =
        Query::try_from_uri(request.uri()).unwrap_or(Query(ActionQuery { action: None }));
    let form: BanFormData = match Form::from_request(request, &state).await {
        Ok(Form(f)) => f,
        Err(_) => return render_inline_flash("error", "Invalid form data"),
    };
    let is_htmx = htmx::is_htmx_request(&headers);
    let client = AdminApiClient::new(state.http_client(), config, &auth.0.session);
    let scope = form.scope.as_deref().unwrap_or("").trim().to_owned();
    let substring = form.substring.as_deref().unwrap_or("").trim().to_owned();
    if scope.is_empty() || substring.is_empty() {
        return render_inline_flash("error", "Scope and substring required");
    }
    let action = aq.action.as_deref().unwrap_or("");
    let (level, msg) = match action {
        "ban" => match client
            .ban_profile_substring(&scope, &substring, form.audit_log_reason.as_deref())
            .await
        {
            Ok(()) => ("success", format!("\"{substring}\" banned for {scope}")),
            Err(error) => {
                tracing::warn!(%error, scope, substring, "admin API request failed: ban profile substring");
                ("error", format!("Failed to ban substring for {scope}"))
            }
        },
        "unban" => match client
            .delete_blocklist_entry(
                PROFILE_SUBSTRING_LIST,
                &substring,
                Some(&scope),
                form.audit_log_reason.as_deref(),
            )
            .await
        {
            Ok(()) => ("success", format!("\"{substring}\" unbanned for {scope}")),
            Err(error) => {
                tracing::warn!(%error, scope, substring, "admin API request failed: unban profile substring");
                ("error", format!("Failed to unban substring for {scope}"))
            }
        },
        "check" => match client
            .check_blocklist_entry(PROFILE_SUBSTRING_LIST, &substring, Some(&scope))
            .await
        {
            Ok(r) if r.banned => ("info", format!("\"{substring}\" IS banned for {scope}")),
            Ok(_) => ("info", format!("\"{substring}\" is NOT banned for {scope}")),
            Err(error) => {
                tracing::warn!(%error, scope, substring, "admin API request failed: check profile substring ban");
                ("error", "Error checking ban status".into())
            }
        },
        _ => ("error", "Unknown action".into()),
    };
    custom_flash(config, &auth.0, is_htmx, level, &msg, &csrf_token)
}

async fn render_ip_block_exemptions_page(
    state: &AppState,
    auth: &AuthContext,
    flash: Option<&FlashMessage>,
    csrf_token: &str,
    after: Option<&str>,
) -> Response {
    let config = state.config();
    let client = AdminApiClient::new(state.http_client(), config, &auth.session);
    let entries = match client.list_ip_block_exempt_emails(after).await {
        Ok(page) => Some(page),
        Err(error) => {
            tracing::warn!(%error, "admin API request failed: list IP block exempt emails");
            None
        }
    };
    let markup = templates::pages::ip_block_exemptions::ip_block_exemptions_page(
        config,
        auth,
        flash,
        csrf_token,
        entries.as_ref(),
    );
    Html(markup.into_string()).into_response()
}

async fn ip_block_exemptions(
    State(state): State<AppState>,
    auth: axum::Extension<AuthContext>,
    request: Request,
) -> Response {
    let csrf_token = csrf::get_csrf_token(&request);
    let Query(query): Query<UrlDomainListQuery> =
        Query::try_from_uri(request.uri()).unwrap_or(Query(UrlDomainListQuery { after: None }));
    let after = query.after.as_deref().filter(|value| !value.is_empty());
    render_ip_block_exemptions_page(&state, &auth.0, None, &csrf_token, after).await
}

pub(super) async fn execute_ip_block_exemption(
    client: &AdminApiClient,
    action: &str,
    email: &str,
    duration_hours: Option<&str>,
    audit_log_reason: Option<&str>,
) -> (&'static str, String) {
    match action {
        "add" => {
            let Ok(hours) = duration_hours.unwrap_or("0").trim().parse::<u32>() else {
                return ("error", "Invalid expiry".into());
            };
            match client
                .add_ip_block_exempt_email(email, hours, audit_log_reason)
                .await
            {
                Ok(()) => ("success", format!("{email} is now exempt")),
                Err(error) => {
                    tracing::warn!(%error, "admin API request failed: add IP block exempt email");
                    ("error", format!("Failed to add {email}"))
                }
            }
        }
        "remove" => match client
            .delete_blocklist_entry(IP_BLOCK_EXEMPT_EMAIL_LIST, email, None, audit_log_reason)
            .await
        {
            Ok(()) => ("success", format!("{email} is no longer exempt")),
            Err(error) => {
                tracing::warn!(%error, "admin API request failed: remove IP block exempt email");
                ("error", format!("Failed to remove {email}"))
            }
        },
        "check" => match client
            .check_blocklist_entry(IP_BLOCK_EXEMPT_EMAIL_LIST, email, None)
            .await
        {
            Ok(r) if r.banned => match r.expires_at {
                Some(expires_at) => ("info", format!("{email} is exempt until {expires_at}")),
                None => ("info", format!("{email} is exempt with no expiry")),
            },
            Ok(_) => ("info", format!("{email} is not exempt")),
            Err(error) => {
                tracing::warn!(%error, "admin API request failed: check IP block exempt email");
                ("error", "Error checking the exemption".into())
            }
        },
        _ => ("error", "Unknown action".into()),
    }
}

async fn ip_block_exemptions_post(
    State(state): State<AppState>,
    headers: HeaderMap,
    auth: axum::Extension<AuthContext>,
    request: Request,
) -> Response {
    let config = state.config();
    let csrf_token = csrf::get_csrf_token(&request);
    let Query(aq): Query<ActionQuery> =
        Query::try_from_uri(request.uri()).unwrap_or(Query(ActionQuery { action: None }));
    let form: BanFormData = match Form::from_request(request, &state).await {
        Ok(Form(f)) => f,
        Err(_) => return render_inline_flash("error", "Invalid form data"),
    };
    let is_htmx = htmx::is_htmx_request(&headers);
    let client = AdminApiClient::new(state.http_client(), config, &auth.0.session);
    let email = form.email.as_deref().unwrap_or("").trim().to_owned();
    if email.is_empty() {
        return render_inline_flash("error", "Email address is required");
    }
    let (level, msg) = execute_ip_block_exemption(
        &client,
        aq.action.as_deref().unwrap_or(""),
        &email,
        form.duration_hours.as_deref(),
        form.audit_log_reason.as_deref(),
    )
    .await;
    if is_htmx {
        return render_inline_flash(level, &msg);
    }
    let flash = to_flash(level, &msg);
    render_ip_block_exemptions_page(&state, &auth.0, Some(&flash), &csrf_token, None).await
}
