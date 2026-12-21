// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::{
    acl,
    api::{
        client::{AdminApiClient, ApiError},
        generated::types::{
            Locale, SupportResourcesReasonSchema, SupportResourcesResponse, SupportTopicSchema,
        },
        support_resources::{SupportOptions, SupportSend, UNKNOWN_COUNTRY},
    },
    config::AdminConfig,
    middleware::{auth::AuthContext, csrf::CsrfToken, flash, htmx},
    state::AppState,
    templates::{
        components::{
            error_display::error_alert,
            support::{SupportOrigin, can_offer_support, support_href},
        },
        layout::{LayoutOptions, admin_layout, admin_layout_ext},
        pages::user_support::{
            CONTENT_LIMIT, SendErrors, SupportDraft, USER_SUPPORT_SCRIPT, UserSupportView,
            back_link, closed_reports_summary, fitting_reason, helplines_key, user_support_body,
            user_support_title,
        },
    },
    utils::{forms::MultiValueForm, snowflake::is_snowflake},
};
use axum::{
    Router,
    extract::{Path, RawQuery, Request, State},
    http::{HeaderMap, HeaderValue, StatusCode},
    response::{Html, IntoResponse, Response},
    routing::get,
};

const SEND_FAILED: &str = "The message couldn't be sent. Nothing was changed.";
const SEND_UNKNOWN: &str = "Couldn't confirm whether the message was sent. If the notice below says a support message just went to this user, it was sent. Don't send it again.";

pub fn router() -> Router<AppState> {
    Router::new().route(
        "/users/{user_id}/support",
        get(user_support_page).post(user_support_send),
    )
}

#[derive(Debug, Default, PartialEq, Eq)]
pub(crate) struct PageOrigin {
    pub report_id: Option<String>,
    pub message: Option<(String, String)>,
}

impl PageOrigin {
    fn as_origin<'a>(&'a self, user_id: &'a str) -> SupportOrigin<'a> {
        SupportOrigin {
            user_id,
            report_id: self.report_id.as_deref(),
            message: self
                .message
                .as_ref()
                .map(|(channel_id, message_id)| (channel_id.as_str(), message_id.as_str())),
        }
    }

    fn is_linked(&self) -> bool {
        self.report_id.is_some() || self.message.is_some()
    }
}

#[derive(Debug, PartialEq)]
pub(crate) struct SendForm {
    pub topic: SupportTopicSchema,
    pub reason: SupportResourcesReasonSchema,
    pub country: Option<String>,
    pub language: Locale,
    pub helpline_ids: Vec<String>,
    pub content: String,
    pub resolve_report_ids: Vec<String>,
}

impl SendForm {
    fn options(&self) -> SupportOptions {
        SupportOptions {
            topic: self.topic,
            reason: self.reason,
            country: Some(
                self.country
                    .clone()
                    .unwrap_or_else(|| UNKNOWN_COUNTRY.to_owned()),
            ),
            language: Some(self.language),
            helpline_ids: Some(self.helpline_ids.clone()),
        }
    }

    fn draft(&self) -> SupportDraft {
        SupportDraft {
            content: self.content.clone(),
            resolve_report_ids: self.resolve_report_ids.clone(),
        }
    }
}

pub(crate) fn page_origin(form: &MultiValueForm) -> PageOrigin {
    PageOrigin {
        report_id: form.clean("report").filter(|id| is_snowflake(id)),
        message: form.clean("message").and_then(|value| {
            let (channel_id, message_id) = value.split_once('/')?;
            (is_snowflake(channel_id) && is_snowflake(message_id))
                .then(|| (channel_id.to_owned(), message_id.to_owned()))
        }),
    }
}

fn is_country_param(value: &str) -> bool {
    value == UNKNOWN_COUNTRY || (value.len() == 2 && value.bytes().all(|b| b.is_ascii_uppercase()))
}

fn is_helpline_id(value: &str) -> bool {
    (1..=64).contains(&value.len())
        && value
            .bytes()
            .all(|b| b.is_ascii_lowercase() || b.is_ascii_digit() || b == b'_')
}

fn helpline_values(form: &MultiValueForm) -> Vec<String> {
    form.values("helpline")
        .iter()
        .filter(|id| is_helpline_id(id))
        .cloned()
        .collect()
}

fn requested_reason(form: &MultiValueForm) -> Option<SupportResourcesReasonSchema> {
    form.first("reason")
        .and_then(|value| SupportResourcesReasonSchema::try_from(value).ok())
}

fn can_close_reports(admin_acls: &[String]) -> bool {
    acl::has_permission(admin_acls, acl::REPORT_VIEW)
        && acl::has_permission(admin_acls, acl::REPORT_RESOLVE)
}

pub(crate) fn page_options(form: &MultiValueForm, origin: &PageOrigin) -> SupportOptions {
    let topic = form
        .first("topic")
        .and_then(|value| SupportTopicSchema::try_from(value).ok())
        .unwrap_or(SupportTopicSchema::SuicideSelfHarm);
    let reason = match requested_reason(form) {
        Some(SupportResourcesReasonSchema::Concern) if origin.is_linked() => {
            SupportResourcesReasonSchema::Concern
        }
        _ => SupportResourcesReasonSchema::CheckIn,
    };
    let country = form
        .clean("country")
        .filter(|value| is_country_param(value));
    let language = form
        .first("language")
        .and_then(|value| Locale::try_from(value).ok());
    let picked_for = helplines_key(topic, country.as_deref());
    let helpline_ids = (form.contains_key("pick")
        && form.first("helplines_for") == Some(picked_for.as_str()))
    .then(|| helpline_values(form));
    SupportOptions {
        topic,
        reason,
        country,
        language,
        helpline_ids,
    }
}

pub(crate) fn normalise_content(content: &str) -> String {
    content.replace("\r\n", "\n").replace('\r', "\n")
}

pub(crate) fn parse_send_form(form: &MultiValueForm) -> Option<SendForm> {
    let country = form
        .first("country")
        .filter(|value| is_country_param(value))?;
    Some(SendForm {
        topic: SupportTopicSchema::try_from(form.first("topic")?).ok()?,
        reason: SupportResourcesReasonSchema::try_from(form.first("reason")?).ok()?,
        country: (country != UNKNOWN_COUNTRY).then(|| country.to_owned()),
        language: Locale::try_from(form.first("language")?).ok()?,
        helpline_ids: helpline_values(form),
        content: normalise_content(form.first("content").unwrap_or_default()),
        resolve_report_ids: form
            .values("resolve_report")
            .iter()
            .filter(|id| is_snowflake(id))
            .cloned()
            .collect(),
    })
}

pub(crate) fn validate_send(send: &SendForm) -> SendErrors {
    let content = if send.content.trim().is_empty() {
        Some("Write a message.".to_owned())
    } else if send.content.encode_utf16().count() > CONTENT_LIMIT {
        Some("Keep the message to 4,000 characters or fewer.".to_owned())
    } else {
        None
    };
    let helplines = send
        .helpline_ids
        .is_empty()
        .then(|| "Choose at least one helpline.".to_owned());
    let invalid = content.is_some() || helplines.is_some();
    SendErrors {
        summary: invalid.then(|| "The message wasn't sent. Fix the problems below.".to_owned()),
        content,
        helplines,
        reports: None,
    }
}

pub(crate) fn send_reason(send: &SendForm, origin: &PageOrigin) -> SupportResourcesReasonSchema {
    let grounded = !send.resolve_report_ids.is_empty() || origin.message.is_some();
    if send.topic == SupportTopicSchema::ChildExploitation && !grounded {
        SupportResourcesReasonSchema::CheckIn
    } else {
        send.reason
    }
}

pub(crate) fn send_errors_from(error: &ApiError) -> SendErrors {
    let summary = |text: &str| SendErrors {
        summary: Some(text.to_owned()),
        ..SendErrors::default()
    };
    match error {
        ApiError::Http { status: 429, .. } => {
            summary("Too many support messages to this user. Try again in a few minutes.")
        }
        ApiError::Http { status: 409, .. } => summary(
            "Someone else is sending a support message to this user. Try again in a minute.",
        ),
        ApiError::Http { status: 403, .. } => summary(
            "You don't have permission to do this. Nothing was changed.",
        ),
        ApiError::Http { status: 400, .. } if error.has_field_error("helpline_ids") => SendErrors {
            summary: Some("The message wasn't sent. Fix the problems below.".to_owned()),
            helplines: Some("Choose helplines from the list for this topic and country.".to_owned()),
            ..SendErrors::default()
        },
        ApiError::Http { status: 400, .. } if error.has_field_error("resolve_report_ids") => SendErrors {
            summary: Some("The message wasn't sent. Fix the problems below.".to_owned()),
            reports: Some("A ticked report is already closed or isn't about this user.".to_owned()),
            ..SendErrors::default()
        },
        ApiError::Http { status: 400, .. } if error.has_field_error("reason") => SendErrors {
            summary: Some("The message wasn't sent. Fix the problems below.".to_owned()),
            reports: Some(
                "The message says someone was worried about them. Keep a report ticked, or change the opening."
                    .to_owned(),
            ),
            ..SendErrors::default()
        },
        ApiError::Http { status: 400, .. } if error.has_field_error("content") => SendErrors {
            summary: Some("The message wasn't sent. Fix the problems below.".to_owned()),
            content: Some(
                error
                    .detail_message()
                    .unwrap_or_else(|| "Check the message.".to_owned()),
            ),
            ..SendErrors::default()
        },
        ApiError::Http { status: 400, .. } => SendErrors {
            summary: Some(
                error
                    .detail_message()
                    .map_or_else(|| SEND_FAILED.to_owned(), |detail| format!("{SEND_FAILED} {detail}")),
            ),
            ..SendErrors::default()
        },
        ApiError::Http { status, .. } if *status == 502 || (400..500).contains(status) => {
            summary(SEND_FAILED)
        }
        _ => summary(SEND_UNKNOWN),
    }
}

fn navigate_with_toast(url: &str, flash: &flash::FlashData) -> Response {
    let mut response = StatusCode::OK.into_response();
    if let Ok(value) = HeaderValue::from_str(url) {
        response.headers_mut().insert("hx-location", value);
    }
    htmx::add_toast_header(&mut response, flash);
    response
}

fn error_page(
    config: &AdminConfig,
    auth: &AuthContext,
    status: StatusCode,
    message: &str,
) -> Response {
    let markup = admin_layout(
        config,
        auth,
        "Offer support",
        "users",
        None,
        error_alert(message),
    );
    (status, Html(markup.into_string())).into_response()
}

fn load_error_message(error: &ApiError) -> &'static str {
    match error {
        ApiError::Http { status: 404, .. } => "User not found.",
        ApiError::Http { status: 403, .. } => "You don't have permission to offer support.",
        _ => "Couldn't load support resources for this user.",
    }
}

struct PageRender<'a> {
    user_id: &'a str,
    origin: &'a PageOrigin,
    data: &'a SupportResourcesResponse,
    draft: Option<&'a SupportDraft>,
    errors: &'a SendErrors,
}

fn render_page(
    config: &AdminConfig,
    auth: &AuthContext,
    csrf_token: &str,
    page: &PageRender<'_>,
) -> Response {
    let body = user_support_body(&UserSupportView {
        base: &config.base_path,
        origin: page.origin.as_origin(page.user_id),
        data: page.data,
        csrf_token,
        can_close_reports: can_close_reports(auth.acls()),
        now: time::OffsetDateTime::now_utc().unix_timestamp(),
        draft: page.draft,
        errors: page.errors,
    });
    let markup = admin_layout_ext(
        config,
        auth,
        &user_support_title(page.data),
        "users",
        None,
        body,
        LayoutOptions {
            extra_scripts: Some(USER_SUPPORT_SCRIPT),
            csrf_token,
            ..LayoutOptions::default()
        },
    );
    Html(markup.into_string()).into_response()
}

fn refused(config: &AdminConfig, auth: &AuthContext, user_id: &str) -> Option<Response> {
    if !can_offer_support(auth.acls()) {
        return Some(error_page(
            config,
            auth,
            StatusCode::FORBIDDEN,
            "You don't have permission to offer support.",
        ));
    }
    (!is_snowflake(user_id))
        .then(|| error_page(config, auth, StatusCode::NOT_FOUND, "User not found."))
}

async fn user_support_page(
    State(state): State<AppState>,
    auth: axum::Extension<AuthContext>,
    csrf: axum::Extension<CsrfToken>,
    Path(user_id): Path<String>,
    RawQuery(query): RawQuery,
) -> Response {
    let config = state.config();
    if let Some(response) = refused(config, &auth.0, &user_id) {
        return response;
    }
    let form = MultiValueForm::parse(query.unwrap_or_default().as_bytes());
    let origin = page_origin(&form);
    let mut options = page_options(&form, &origin);
    let client = AdminApiClient::new(state.http_client(), config, &auth.0.session);
    let mut loaded = client.get_support_resources(&user_id, &options).await;
    if let Ok(data) = &loaded {
        let reason = fitting_reason(
            requested_reason(&form),
            &origin.as_origin(&user_id),
            data,
            can_close_reports(auth.0.acls()),
        );
        if reason != data.reason {
            options.reason = reason;
            loaded = client.get_support_resources(&user_id, &options).await;
        }
    }
    match loaded {
        Ok(data) => render_page(
            config,
            &auth.0,
            &csrf.0.0,
            &PageRender {
                user_id: &user_id,
                origin: &origin,
                data: &data,
                draft: None,
                errors: &SendErrors::default(),
            },
        ),
        Err(error) => {
            tracing::warn!(%error, "admin API request failed: load support resources");
            error_page(config, &auth.0, StatusCode::OK, load_error_message(&error))
        }
    }
}

async fn user_support_send(
    State(state): State<AppState>,
    headers: HeaderMap,
    auth: axum::Extension<AuthContext>,
    csrf: axum::Extension<CsrfToken>,
    Path(user_id): Path<String>,
    RawQuery(query): RawQuery,
    request: Request,
) -> Response {
    let config = state.config();
    if let Some(response) = refused(config, &auth.0, &user_id) {
        return response;
    }
    let origin = page_origin(&MultiValueForm::parse(query.unwrap_or_default().as_bytes()));
    let page_href = support_href(&config.base_path, &origin.as_origin(&user_id));
    let Some(form) = MultiValueForm::from_request(request).await else {
        return flash::redirect_error(config, &page_href, "Invalid form data");
    };
    let Some(send) = parse_send_form(&form) else {
        return flash::redirect_error(
            config,
            &page_href,
            "The page was out of date. Check the message and send it again.",
        );
    };
    let client = AdminApiClient::new(state.http_client(), config, &auth.0.session);
    let mut errors = validate_send(&send);
    if errors.is_empty() {
        let result = client
            .send_support_resources(
                &user_id,
                &SupportSend {
                    topic: send.topic,
                    reason: send_reason(&send, &origin),
                    country: send.country.as_deref(),
                    language: send.language,
                    helpline_ids: &send.helpline_ids,
                    content: &send.content,
                    message_id: origin
                        .message
                        .as_ref()
                        .map(|(_, message_id)| message_id.as_str()),
                    resolve_report_ids: &send.resolve_report_ids,
                },
            )
            .await;
        match result {
            Ok(sent) => {
                let message = closed_reports_summary(
                    sent.resolved_report_ids.len(),
                    sent.failed_report_ids.len(),
                );
                let flash = if sent.failed_report_ids.is_empty() {
                    flash::FlashData::success(message)
                } else {
                    flash::FlashData::info(message)
                };
                let (back, _) = back_link(&config.base_path, &origin.as_origin(&user_id));
                if htmx::is_htmx_request(&headers) {
                    return navigate_with_toast(&back, &flash);
                }
                return flash::redirect_with_flash(&back, flash, config.secure_cookies());
            }
            Err(error) => {
                tracing::warn!(%error, "admin API request failed: send support resources");
                errors = send_errors_from(&error);
            }
        }
    }
    match client
        .get_support_resources(&user_id, &send.options())
        .await
    {
        Ok(data) => render_page(
            config,
            &auth.0,
            &csrf.0.0,
            &PageRender {
                user_id: &user_id,
                origin: &origin,
                data: &data,
                draft: Some(&send.draft()),
                errors: &errors,
            },
        ),
        Err(error) => {
            tracing::warn!(%error, "admin API request failed: reload support resources");
            error_page(config, &auth.0, StatusCode::OK, load_error_message(&error))
        }
    }
}
