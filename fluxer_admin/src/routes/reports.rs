// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::{
    acl,
    api::{
        client::{AdminApiClient, ApiError, ApiResultExt},
        generated::types::{UpdateReportRequestOutcome, UpdateReportRequestResolution},
        reports::SearchReportsParams,
        types::{ReportEntry, SearchReportsResponse},
    },
    config::AdminConfig,
    middleware::{
        auth::AuthContext,
        csrf,
        flash::{self, FlashData},
        htmx,
    },
    routes::{auth::extract_cookie, report_queue},
    session::cookie_name,
    state::AppState,
    templates,
    templates::{
        components::report_category::report_queue_next_href,
        pages::{report_detail::ResolutionChoice, reports_list::ReportsView},
    },
    utils::{
        forms::clean_string, plural::count_noun, snowflake::is_snowflake,
        timestamps::format_admin_timestamp,
    },
};
use axum::{
    Form, Router,
    extract::{FromRequest, Path, Query, Request, State},
    http::{HeaderMap, HeaderValue, header},
    response::{Html, IntoResponse, Redirect, Response},
    routing::get,
};
use serde::Deserialize;
use std::sync::Arc;

const MAX_REPORT_OFFSET: u64 = 10_000;
const MAX_REPORT_GROUP_OFFSET: u64 = 1_000;
const MAX_GROUP_REPORTS: u32 = 100;
const MAX_GROUP_MESSAGE_CONTEXTS: usize = 10;

#[derive(Deserialize)]
struct ReportsQuery {
    q: Option<String>,
    status: Option<String>,
    #[serde(rename = "type")]
    report_type: Option<String>,
    category: Option<String>,
    reason: Option<String>,
    reporter_id: Option<String>,
    reported_user_id: Option<String>,
    reported_webhook_id: Option<String>,
    reported_guild_id: Option<String>,
    reported_channel_id: Option<String>,
    guild_context_id: Option<String>,
    resolved_by_admin_id: Option<String>,
    sort: Option<String>,
    limit: Option<u32>,
    page: Option<u32>,
    view: Option<String>,
    target: Option<String>,
    after: Option<i64>,
    queue: Option<String>,
}

#[derive(Deserialize)]
struct LegalHoldForm {
    #[serde(default)]
    _csrf: Option<String>,
    #[serde(default)]
    legal_hold_until: Option<String>,
    #[serde(default)]
    legal_hold_reason: Option<String>,
    #[serde(default)]
    clear: Option<String>,
}

#[derive(Deserialize)]
struct NoteForm {
    #[serde(default)]
    _csrf: Option<String>,
    #[serde(default)]
    body: Option<String>,
}

#[derive(Deserialize)]
struct DeleteForm {
    #[serde(default)]
    _csrf: Option<String>,
    #[serde(default)]
    confirm: Option<String>,
    #[serde(default)]
    audit_log_reason: Option<String>,
}

#[derive(Deserialize)]
struct ResolveForm {
    #[serde(default)]
    _csrf: Option<String>,
    #[serde(default)]
    resolution: Option<String>,
    #[serde(default)]
    outcome: Option<String>,
    #[serde(default)]
    duplicate_of: Option<String>,
    #[serde(default)]
    public_comment: Option<String>,
    #[serde(default)]
    notify_reporter: Option<String>,
    #[serde(default)]
    notify_reporter_present: Option<String>,
    #[serde(default)]
    queue: Option<String>,
}

#[derive(Deserialize)]
struct ReportDetailQuery {
    queue: Option<String>,
}

pub fn router() -> Router<AppState> {
    Router::new()
        .route("/reports", get(reports_list))
        .route("/reports/group", get(report_group))
        .route(
            "/reports/group/resolve",
            axum::routing::post(report_group_resolve),
        )
        .route("/reports/{report_id}", get(report_detail))
        .route("/reports/{report_id}/fragment", get(report_fragment))
        .route(
            "/reports/{report_id}/resolve",
            axum::routing::post(report_resolve),
        )
        .route(
            "/reports/{report_id}/notes",
            axum::routing::post(report_note),
        )
        .route(
            "/reports/{report_id}/legal-hold",
            axum::routing::post(report_legal_hold),
        )
        .route(
            "/reports/{report_id}/delete",
            axum::routing::post(report_delete),
        )
}

async fn reports_list(
    State(state): State<AppState>,
    headers: HeaderMap,
    auth: axum::Extension<AuthContext>,
    Query(query): Query<ReportsQuery>,
    request: Request,
) -> Response {
    let csrf_token = csrf::get_csrf_token(&request);
    let chosen_view = query.view.as_deref().and_then(ReportsView::parse);
    let view = chosen_view
        .unwrap_or_else(|| saved_reports_view(&headers, state.config().secure_cookies()));
    let skipped = report_queue::queue_skip_topics(&headers, state.config().secure_cookies());
    let queue = acl::has_permission(auth.0.acls(), acl::REPORT_RESOLVE).then_some(
        templates::pages::reports_list::ReportQueueCard {
            skipped: &skipped,
            csrf_token: &csrf_token,
            view: chosen_view
                .unwrap_or_else(|| saved_queue_view(&headers, state.config().secure_cookies())),
        },
    );
    let mut response = match view {
        ReportsView::Grouped => report_groups_list(&state, &auth.0, &query, queue).await,
        ReportsView::Flat => flat_reports_list(&state, &auth.0, &query, None, queue).await,
    };
    if let Some(view) = chosen_view {
        remember_reports_view(&mut response, view, state.config().secure_cookies());
    }
    response
}

const REPORTS_VIEW_COOKIE: &str = "admin_reports_view";

pub(crate) fn saved_reports_view(headers: &HeaderMap, secure: bool) -> ReportsView {
    extract_cookie(headers, REPORTS_VIEW_COOKIE, secure)
        .as_deref()
        .and_then(ReportsView::parse)
        .unwrap_or(ReportsView::Grouped)
}

pub(crate) fn saved_queue_view(headers: &HeaderMap, secure: bool) -> ReportsView {
    extract_cookie(headers, REPORTS_VIEW_COOKIE, secure)
        .as_deref()
        .and_then(ReportsView::parse)
        .unwrap_or(ReportsView::Flat)
}

pub(crate) fn remember_reports_view(response: &mut Response, view: ReportsView, secure: bool) {
    let secure_flag = if secure { "; Secure" } else { "" };
    let cookie = format!(
        "{}={}; Path=/; HttpOnly; SameSite=Lax; Max-Age=31536000{secure_flag}",
        cookie_name(REPORTS_VIEW_COOKIE, secure),
        view.as_str()
    );
    if let Ok(value) = HeaderValue::from_str(&cookie) {
        response.headers_mut().append(header::SET_COOKIE, value);
    }
}

fn report_search_params<'a>(
    query: &'a ReportsQuery,
    search_query: Option<&'a str>,
    reason: Option<&'a str>,
    status: &str,
) -> SearchReportsParams<'a> {
    SearchReportsParams {
        query: search_query,
        status: status.parse::<i32>().ok(),
        report_type: query
            .report_type
            .as_deref()
            .and_then(|s| s.parse::<i32>().ok()),
        category: query.category.as_deref().filter(|value| !value.is_empty()),
        reason,
        reporter_id: query.reporter_id.as_deref(),
        reported_user_id: query.reported_user_id.as_deref(),
        reported_webhook_id: query.reported_webhook_id.as_deref(),
        reported_guild_id: query.reported_guild_id.as_deref(),
        reported_channel_id: query.reported_channel_id.as_deref(),
        guild_context_id: query.guild_context_id.as_deref(),
        resolved_by_admin_id: query.resolved_by_admin_id.as_deref(),
        ..Default::default()
    }
}

fn report_filters<'a>(
    query: &'a ReportsQuery,
    search_query: Option<&'a str>,
    reason: Option<&'a str>,
    status: &'a str,
    view: ReportsView,
    queue: Option<templates::pages::reports_list::ReportQueueCard<'a>>,
) -> templates::pages::reports_list::ReportFilters<'a> {
    let default_sort = match view {
        ReportsView::Grouped => "reportedAt_asc",
        ReportsView::Flat => "reportedAt_desc",
    };
    templates::pages::reports_list::ReportFilters {
        query: search_query,
        status: Some(status),
        report_type: query.report_type.as_deref(),
        category: query.category.as_deref(),
        reason,
        reporter_id: query.reporter_id.as_deref(),
        reported_user_id: query.reported_user_id.as_deref(),
        reported_webhook_id: query.reported_webhook_id.as_deref(),
        reported_guild_id: query.reported_guild_id.as_deref(),
        reported_channel_id: query.reported_channel_id.as_deref(),
        guild_context_id: query.guild_context_id.as_deref(),
        resolved_by_admin_id: query.resolved_by_admin_id.as_deref(),
        sort: query.sort.as_deref().unwrap_or(default_sort),
        view,
        notice: None,
        queue,
    }
}

async fn flat_reports_list(
    state: &AppState,
    auth: &AuthContext,
    query: &ReportsQuery,
    notice: Option<&str>,
    queue: Option<templates::pages::reports_list::ReportQueueCard<'_>>,
) -> Response {
    let config = state.config();
    let page = query.page.unwrap_or(0);
    let limit = query.limit.unwrap_or(25).clamp(1, 200);
    let offset = u64::from(page) * u64::from(limit);
    if offset > MAX_REPORT_OFFSET {
        return reports_error_page(
            config,
            auth,
            "That page is out of range. The reports search returns at most the first 10000 reports. Narrow the filters and start again.",
        );
    }
    let search_query = query.q.as_deref().and_then(clean_string);
    let (sort_by, sort_order) = decode_sort(query.sort.as_deref());
    let client = AdminApiClient::new(state.http_client(), config, &auth.session);
    let status = status_filter(query);
    let reason = query.reason.as_deref().and_then(clean_string);
    let params = SearchReportsParams {
        sort_by: Some(sort_by),
        sort_order: Some(sort_order),
        limit,
        offset,
        ..report_search_params(query, search_query.as_deref(), reason.as_deref(), status)
    };
    let (reports, reasons) = tokio::join!(
        client.search_reports(&params),
        state.report_reasons(&client)
    );
    let reports = reports.log_error("search reports");
    let markup = templates::pages::reports_list::reports_list_page(
        config,
        auth,
        reports.as_ref(),
        &templates::pages::reports_list::ReportFilters {
            notice,
            ..report_filters(
                query,
                search_query.as_deref(),
                reason.as_deref(),
                status,
                ReportsView::Flat,
                queue,
            )
        },
        reasons.as_deref(),
        page,
        limit,
    );
    Html(markup.into_string()).into_response()
}

async fn report_groups_list(
    state: &AppState,
    auth: &AuthContext,
    query: &ReportsQuery,
    queue: Option<templates::pages::reports_list::ReportQueueCard<'_>>,
) -> Response {
    let config = state.config();
    let page = query.page.unwrap_or(0);
    let limit = query.limit.unwrap_or(25).clamp(1, 100);
    let offset = u64::from(page) * u64::from(limit);
    if offset > MAX_REPORT_GROUP_OFFSET {
        return reports_error_page(
            config,
            auth,
            "That page is out of range. The grouped queue shows at most the first 1000 groups. Narrow the filters and start again.",
        );
    }
    let search_query = query.q.as_deref().and_then(clean_string);
    let client = AdminApiClient::new(state.http_client(), config, &auth.session);
    let status = status_filter(query);
    let reason = query.reason.as_deref().and_then(clean_string);
    let (_, sort_order) = decode_sort(query.sort.as_deref().or(Some("reportedAt_asc")));
    let params = SearchReportsParams {
        sort_order: Some(sort_order),
        limit,
        offset,
        ..report_search_params(query, search_query.as_deref(), reason.as_deref(), status)
    };
    let (groups, reasons) = tokio::join!(
        client.list_report_groups(&params),
        state.report_reasons(&client)
    );
    let groups = groups.log_error("list report groups");
    if let Some(ungrouped) = groups
        .as_ref()
        .map(|groups| groups.ungrouped_count)
        .filter(|count| *count > 0)
    {
        let notice = format!(
            "Grouping is not ready yet because {} still need a search index refresh. Showing the flat list until then.",
            count_noun(ungrouped, "report", "reports")
        );
        return flat_reports_list(state, auth, query, Some(&notice), queue).await;
    }
    let markup = templates::pages::report_groups::report_groups_page(
        config,
        auth,
        groups.as_ref(),
        &report_filters(
            query,
            search_query.as_deref(),
            reason.as_deref(),
            status,
            ReportsView::Grouped,
            queue,
        ),
        reasons.as_deref(),
        page,
        limit,
    );
    Html(markup.into_string()).into_response()
}

pub(crate) fn valid_target_key(value: &str) -> Option<&str> {
    let (kind, id) = value.trim().split_once(':')?;
    let known = matches!(kind, "user" | "webhook" | "guild" | "message" | "report");
    (known && is_snowflake(id)).then_some(value.trim())
}

fn group_status_filter(query: &ReportsQuery) -> &str {
    match query.status.as_deref().map(str::trim) {
        Some("") | Some(STATUS_ALL) => STATUS_ALL,
        Some(status) => status,
        None => STATUS_PENDING,
    }
}

async fn report_group(
    State(state): State<AppState>,
    headers: HeaderMap,
    auth: axum::Extension<AuthContext>,
    Query(query): Query<ReportsQuery>,
    request: Request,
) -> Response {
    let config = state.config();
    let Some(target_key) = query.target.as_deref().and_then(valid_target_key) else {
        return reports_error_page(config, &auth.0, "That group link is not valid.");
    };
    let csrf_token = csrf::get_csrf_token(&request);
    let loaded_at = time::OffsetDateTime::now_utc();
    let in_queue = query.queue.as_deref() == Some("1");
    let page = if in_queue { 0 } else { query.page.unwrap_or(0) };
    let offset = u64::from(page) * u64::from(MAX_GROUP_REPORTS);
    let search_query = query.q.as_deref().and_then(clean_string);
    let reason = query.reason.as_deref().and_then(clean_string);
    let status = group_status_filter(&query);
    let client = Arc::new(AdminApiClient::new(
        state.http_client(),
        config,
        &auth.0.session,
    ));
    let reports = if in_queue {
        let Some(me) = auth.0.admin_user.as_ref().map(|admin| admin.id.as_str()) else {
            return reports_error_page(config, &auth.0, "Sign in again to use the report queue.");
        };
        let skipped = report_queue::queue_skip_topics(&headers, config.secure_cookies());
        report_queue::claim_group(&client, target_key, &skipped, me)
            .await
            .log_error("claim report group for queue")
            .map(|reports| SearchReportsResponse {
                total: reports.len() as u64,
                offset: 0,
                limit: u64::from(MAX_GROUP_REPORTS),
                reports,
            })
    } else {
        let params = SearchReportsParams {
            target_key: Some(target_key),
            sort_by: Some("reportedAt"),
            sort_order: Some("asc"),
            limit: MAX_GROUP_REPORTS,
            offset,
            ..report_search_params(&query, search_query.as_deref(), reason.as_deref(), status)
        };
        client
            .search_reports(&params)
            .await
            .log_error("load report group")
    };
    let Some(reports) = reports else {
        return reports_error_page(config, &auth.0, "Failed to load the reports in this group.");
    };
    if in_queue && reports.reports.is_empty() {
        let next = report_queue_next_href(&config.base_path);
        return match request.extensions().get::<FlashData>() {
            Some(flash) => {
                flash::redirect_with_flash(&next, flash.clone(), config.secure_cookies())
            }
            None => Redirect::to(&next).into_response(),
        };
    }
    let mut message_reports = Vec::new();
    for report_id in first_report_per_message(&reports.reports)
        .into_iter()
        .take(MAX_GROUP_MESSAGE_CONTEXTS)
    {
        if let Some(report) = client
            .get_report(report_id)
            .await
            .log_error("load report group message context")
        {
            message_reports.push(report);
        }
    }
    let profile_report = match target_key.split_once(':').map(|(kind, _)| kind) {
        Some("user" | "guild") => match reports.reports.last() {
            Some(newest) => client
                .get_report(&newest.report_id)
                .await
                .log_error("load newest report in group"),
            None => None,
        },
        _ => None,
    };
    let live = match profile_report.as_ref() {
        Some(report) => load_live_profile(&client, &auth.0, report).await,
        None => templates::pages::report_detail::LiveProfile::default(),
    };
    let filters = report_filters(
        &query,
        search_query.as_deref(),
        reason.as_deref(),
        status,
        ReportsView::Grouped,
        None,
    );
    let markup = templates::pages::report_group::report_group_page(
        config,
        &auth.0,
        &templates::pages::report_group::ReportGroupView {
            target_key,
            filters: &filters,
            reports: &reports,
            message_reports: &message_reports,
            page,
            page_size: MAX_GROUP_REPORTS,
            loaded_at: loaded_at.unix_timestamp(),
            after: query.after,
            csrf_token: &csrf_token,
            in_queue,
            profile: profile_report.as_ref().map(|report| (report, &live)),
        },
    );
    Html(markup.into_string()).into_response()
}

fn first_report_per_message(reports: &[ReportEntry]) -> Vec<&str> {
    let mut seen = std::collections::HashSet::new();
    reports
        .iter()
        .filter_map(|report| {
            let message_id = report.reported_message_id.as_deref()?;
            seen.insert(message_id).then_some(report.report_id.as_str())
        })
        .collect()
}

#[derive(Deserialize)]
struct GroupResolveForm {
    #[serde(default)]
    report_ids: Option<String>,
    #[serde(default)]
    back: Option<String>,
    #[serde(default)]
    loaded_at: Option<String>,
    #[serde(flatten)]
    resolve: ResolveForm,
}

async fn report_group_resolve(
    State(state): State<AppState>,
    auth: axum::Extension<AuthContext>,
    request: Request,
) -> Response {
    let config = state.config();
    let base = &config.base_path;
    let queue = format!("{base}/reports");
    let skipped = report_queue::queue_skip_topics(request.headers(), config.secure_cookies());
    let navigates = htmx::is_htmx_request(request.headers())
        && htmx::targets(request.headers(), "flash-container");
    let go = |url: &str, flash: FlashData| {
        if navigates {
            htmx::navigate_with_flash(url, &flash, config.secure_cookies())
        } else {
            flash::redirect_with_flash(url, flash, config.secure_cookies())
        }
    };
    let form: GroupResolveForm = match Form::from_request(request, &state).await {
        Ok(Form(f)) => f,
        Err(error) => {
            tracing::warn!(%error, "failed to parse report group resolve form");
            return flash::redirect_error(config, &queue, "Invalid form data");
        }
    };
    let group_prefix = format!("{base}/reports/group?");
    let back = form
        .back
        .as_deref()
        .filter(|back| back.starts_with(&group_prefix))
        .unwrap_or(&queue)
        .to_owned();
    let report_ids: Vec<&str> = form
        .report_ids
        .as_deref()
        .unwrap_or("")
        .split(',')
        .map(str::trim)
        .filter(|id| is_snowflake(id))
        .collect();
    if report_ids.is_empty() {
        return flash::redirect_error(config, &back, "There are no reports to resolve");
    }
    let choice = match resolve_choice(&form.resolve) {
        Ok(choice) => choice,
        Err(message) => return flash::redirect_error(config, &back, message),
    };
    let client = AdminApiClient::new(state.http_client(), config, &auth.0.session);
    let result = client
        .resolve_reports(
            &report_ids,
            choice.resolution,
            choice.outcome,
            choice.duplicate_of.as_deref(),
            choice.public_comment.as_deref(),
            choice.notify_reporter,
        )
        .await;
    let response = match result {
        Ok(response) => response,
        Err(error) => {
            tracing::warn!(%error, "admin API request failed: resolve report group");
            return flash::redirect_with_flash(
                &back,
                FlashData::error(error.refusal_message("Failed to resolve the reports")),
                config.secure_cookies(),
            );
        }
    };
    let count = |wanted: &str| {
        response
            .results
            .iter()
            .filter(|result| result.result == wanted)
            .count() as u64
    };
    let mut summary = format!(
        "Resolved {} as {}.",
        count_noun(count("resolved"), "report", "reports"),
        choice.label.to_lowercase()
    );
    let already = count("already_resolved") + count("not_found");
    if already > 0 {
        summary.push_str(&format!(
            " {} had already been resolved or deleted.",
            count_noun(already, "report", "reports")
        ));
    }
    let failed = count("failed");
    if failed > 0 {
        summary.push_str(&format!(
            " {} could not be resolved and are still open.",
            count_noun(failed, "report", "reports")
        ));
    }
    let target_key = back
        .split_once("target=")
        .and_then(|(_, rest)| rest.split('&').next())
        .and_then(|value| urlencoding::decode(value).ok())
        .map(|value| value.into_owned());
    let in_queue = form.resolve.queue.as_deref() == Some("1");
    let me = auth.0.admin_user.as_ref().map(|admin| admin.id.as_str());
    let still_open = match (target_key.as_deref(), me) {
        (Some(target_key), Some(me)) if in_queue => {
            report_queue::pending_group_reports(&client, target_key)
                .await
                .log_error("count open reports in queue group")
                .map_or(0, |reports| {
                    report_queue::group_reports_open_to(reports, &skipped, me).len() as u64
                })
        }
        (Some(target_key), _) => client
            .search_reports(&SearchReportsParams {
                target_key: Some(target_key),
                status: Some(0),
                limit: 1,
                ..Default::default()
            })
            .await
            .log_error("count open reports in group")
            .map_or(0, |reports| reports.total),
        (None, _) => 0,
    };
    if in_queue && still_open == 0 && failed == 0 {
        summary.push_str(" Opening the next user or community.");
    }
    let flash = if failed > 0 {
        FlashData::error(summary)
    } else {
        FlashData::success(summary)
    };
    if in_queue && still_open == 0 {
        return go(&report_queue_next_href(base), flash);
    }
    if still_open == 0 {
        return go(&queue, flash);
    }
    let after = form
        .loaded_at
        .as_deref()
        .and_then(|value| value.parse::<i64>().ok())
        .map(|loaded_at| format!("&after={loaded_at}"))
        .unwrap_or_default();
    let back = strip_after_param(&back);
    go(&format!("{back}{after}"), flash)
}

fn strip_after_param(url: &str) -> String {
    let Some((path, query)) = url.split_once('?') else {
        return url.to_owned();
    };
    let kept = query
        .split('&')
        .filter(|pair| !pair.starts_with("after="))
        .collect::<Vec<_>>()
        .join("&");
    format!("{path}?{kept}")
}

struct ResolveChoice {
    resolution: UpdateReportRequestResolution,
    label: &'static str,
    outcome: Option<UpdateReportRequestOutcome>,
    duplicate_of: Option<String>,
    public_comment: Option<String>,
    notify_reporter: bool,
}

fn resolve_choice(form: &ResolveForm) -> Result<ResolveChoice, &'static str> {
    let Some(choice) =
        templates::pages::report_detail::resolution_choice(form.resolution.as_deref())
    else {
        return Err(RESOLUTION_REQUIRED);
    };
    let resolution = choice.resolution();
    let outcome = match choice {
        ResolutionChoice::NoViolation => Some(UpdateReportRequestOutcome::NoViolation),
        ResolutionChoice::SupportOffered => Some(UpdateReportRequestOutcome::SupportOffered),
        ResolutionChoice::Actioned => form
            .outcome
            .as_deref()
            .and_then(|value| UpdateReportRequestOutcome::try_from(value).ok())
            .filter(|outcome| {
                !matches!(
                    outcome,
                    UpdateReportRequestOutcome::NoViolation
                        | UpdateReportRequestOutcome::SupportOffered
                )
            }),
        ResolutionChoice::Duplicate => None,
    };
    let duplicate_of = form
        .duplicate_of
        .as_deref()
        .and_then(duplicate_report_id)
        .map(str::to_owned);
    match resolution {
        UpdateReportRequestResolution::Actioned if outcome.is_none() => {
            return Err(OUTCOME_REQUIRED);
        }
        UpdateReportRequestResolution::Duplicate if duplicate_of.is_none() => {
            return Err(DUPLICATE_OF_REQUIRED);
        }
        _ => {}
    }
    Ok(ResolveChoice {
        resolution,
        label: choice.label(),
        outcome,
        duplicate_of,
        public_comment: clean_string(form.public_comment.as_deref().unwrap_or("")),
        notify_reporter: form.notify_reporter_present.is_none()
            || form.notify_reporter.as_deref() == Some("true"),
    })
}

fn status_filter(query: &ReportsQuery) -> &str {
    match query.status.as_deref().map(str::trim) {
        Some("") | Some(STATUS_ALL) => STATUS_ALL,
        Some(status) => status,
        None if has_entity_filter(query) => STATUS_ALL,
        None => STATUS_PENDING,
    }
}

fn has_entity_filter(query: &ReportsQuery) -> bool {
    [
        &query.q,
        &query.report_type,
        &query.category,
        &query.reason,
        &query.reporter_id,
        &query.reported_user_id,
        &query.reported_webhook_id,
        &query.reported_guild_id,
        &query.reported_channel_id,
        &query.guild_context_id,
        &query.resolved_by_admin_id,
    ]
    .into_iter()
    .any(|value| {
        value
            .as_deref()
            .is_some_and(|value| !value.trim().is_empty())
    })
}

const STATUS_ALL: &str = "all";
const STATUS_PENDING: &str = "0";

fn reports_error_page(config: &AdminConfig, auth: &AuthContext, message: &str) -> Response {
    let markup = templates::layout::admin_layout(
        config,
        auth,
        "Reports",
        "reports",
        None,
        templates::components::error_display::error_alert(message),
    );
    Html(markup.into_string()).into_response()
}

async fn report_detail(
    State(state): State<AppState>,
    headers: HeaderMap,
    auth: axum::Extension<AuthContext>,
    Path(report_id): Path<String>,
    Query(query): Query<ReportDetailQuery>,
    request: Request,
) -> Response {
    let config = state.config();
    let is_detail_fragment = htmx::targets(&headers, "main-content");
    let csrf_token = csrf::get_csrf_token(&request);
    let client = AdminApiClient::new(state.http_client(), config, &auth.0.session);
    let report = client
        .get_report(&report_id)
        .await
        .log_error("load report detail");
    let in_queue = query.queue.as_deref() == Some("1");
    match report {
        Some(mut report) => {
            if in_queue && report.status == 0 {
                report.review_claim = client
                    .claim_report_review(&report_id)
                    .await
                    .log_error("claim report review")
                    .or(report.review_claim);
            }
            let note_author_ids = note_author_ids(&report);
            let (live, note_authors) =
                tokio::join!(load_live_profile(&client, &auth.0, &report), async {
                    client
                        .lookup_users_by_ids(&note_author_ids)
                        .await
                        .log_error("load report note authors")
                        .unwrap_or_default()
                });
            let markup = templates::pages::report_detail::report_detail_page(
                config,
                &auth.0,
                &report,
                &live,
                &note_authors,
                &csrf_token,
                templates::pages::report_detail::ReportDetailView {
                    is_htmx: is_detail_fragment,
                    in_queue,
                },
            );
            Html(markup.into_string()).into_response()
        }
        None => {
            let base = &config.base_path;
            Redirect::to(&format!("{base}/reports")).into_response()
        }
    }
}

fn note_author_ids(report: &ReportEntry) -> Vec<String> {
    let mut ids: Vec<String> = report
        .notes
        .iter()
        .map(|note| note.author_id.clone())
        .collect();
    ids.sort_unstable();
    ids.dedup();
    ids
}

async fn load_live_profile(
    client: &AdminApiClient,
    auth: &AuthContext,
    report: &ReportEntry,
) -> templates::pages::report_detail::LiveProfile {
    let can = |permission: &str| {
        auth.admin_user
            .as_ref()
            .is_some_and(|admin| acl::has_permission(&admin.acls, permission))
    };
    let snapshot = report.reported_profile_snapshot.as_ref();
    let user_id = snapshot
        .and_then(|snapshot| snapshot.user.as_ref())
        .map(|user| user.id.as_str())
        .filter(|_| can(acl::USER_LOOKUP));
    let guild_id = snapshot
        .and_then(|snapshot| snapshot.guild.as_ref())
        .map(|guild| guild.id.as_str())
        .filter(|_| can(acl::GUILD_LOOKUP));
    let custom_status_user_id = templates::pages::report_detail::custom_status_subject(report)
        .filter(|_| can(acl::USER_LOOKUP));
    let (user, guild, custom_status) = tokio::join!(
        async {
            match user_id {
                Some(id) => client
                    .get_user_by_id(id)
                    .await
                    .log_error("load live reported user"),
                None => None,
            }
        },
        async {
            match guild_id {
                Some(id) => client
                    .lookup_guild(id)
                    .await
                    .log_error("load live reported guild")
                    .flatten(),
                None => None,
            }
        },
        async {
            match custom_status_user_id {
                Some(id) => client
                    .get_user_custom_status(id)
                    .await
                    .log_error("load live reported custom status"),
                None => None,
            }
        }
    );
    templates::pages::report_detail::LiveProfile {
        user,
        guild,
        custom_status,
    }
}

async fn report_fragment(
    State(state): State<AppState>,
    auth: axum::Extension<AuthContext>,
    Path(report_id): Path<String>,
) -> Response {
    let config = state.config();
    let client = AdminApiClient::new(state.http_client(), config, &auth.0.session);
    let report = client
        .get_report(&report_id)
        .await
        .log_error("load report fragment");
    let markup = match report {
        Some(report) => templates::pages::report_detail::report_detail_fragment(config, &report),
        None => maud::html! {
            div data-report-fragment=""
                class="rounded-xl border border-red-200 bg-red-50 p-4 text-red-800 text-sm" {
                "Failed to load report."
            }
        },
    };
    Html(markup.into_string()).into_response()
}

async fn report_resolve(
    State(state): State<AppState>,
    auth: axum::Extension<AuthContext>,
    Path(report_id): Path<String>,
    request: Request,
) -> Response {
    let config = state.config();
    let base = &config.base_path;
    let navigates = htmx::is_htmx_request(request.headers())
        && htmx::targets(request.headers(), "flash-container");
    let mut back = format!("{base}/reports/{report_id}");
    let form: ResolveForm = match Form::from_request(request, &state).await {
        Ok(Form(f)) => f,
        Err(error) => {
            tracing::warn!(%error, report_id, "failed to parse report resolve form");
            return flash::redirect_error(config, &back, "Invalid form data");
        }
    };
    let in_queue = form.queue.as_deref() == Some("1");
    if in_queue {
        back.push_str("?queue=1");
    }
    let choice = match resolve_choice(&form) {
        Ok(choice) => choice,
        Err(message) => return flash::redirect_error(config, &back, message),
    };
    let client = AdminApiClient::new(state.http_client(), config, &auth.0.session);
    let duplicate_of = choice.duplicate_of.as_deref();
    let flash = match client
        .resolve_report(
            &report_id,
            choice.resolution,
            choice.outcome,
            duplicate_of,
            choice.public_comment.as_deref(),
            choice.notify_reporter,
        )
        .await
    {
        Ok(_) if in_queue => {
            let next = report_queue_next_href(base);
            let flash = FlashData::success(format!(
                "Report resolved: {}. Opening the next report.",
                choice.label
            ));
            return if navigates {
                htmx::navigate_with_flash(&next, &flash, config.secure_cookies())
            } else {
                flash::redirect_with_flash(&next, flash, config.secure_cookies())
            };
        }
        Ok(_) => FlashData::success(format!("Report resolved: {}", choice.label)),
        Err(error) => {
            tracing::warn!(%error, report_id, "admin API request failed: resolve report");
            match (&error, duplicate_of) {
                (
                    ApiError::Http {
                        status: 404,
                        message,
                        ..
                    },
                    Some(target),
                ) if message.contains("UNKNOWN_REPORT") => FlashData::error(format!(
                    "No report has the ID {target}. Copy the Report ID from that report's page, not a message, user or decision ID."
                )),
                _ => FlashData::error(error.refusal_message("Failed to resolve report")),
            }
        }
    };
    flash::redirect_with_flash(&back, flash, config.secure_cookies())
}

async fn report_note(
    State(state): State<AppState>,
    auth: axum::Extension<AuthContext>,
    Path(report_id): Path<String>,
    request: Request,
) -> Response {
    let config = state.config();
    let back = format!("{}/reports/{report_id}", config.base_path);
    let form: NoteForm = match Form::from_request(request, &state).await {
        Ok(Form(f)) => f,
        Err(error) => {
            tracing::warn!(%error, report_id, "failed to parse report note form");
            return flash::redirect_error(config, &back, "Invalid form data");
        }
    };
    let Some(body) = clean_string(form.body.as_deref().unwrap_or("")) else {
        return flash::redirect_error(config, &back, "Write a note first");
    };
    let client = AdminApiClient::new(state.http_client(), config, &auth.0.session);
    let flash = match client.annotate_report(&report_id, body).await {
        Ok(_) => FlashData::success("Note added"),
        Err(error) => {
            tracing::warn!(%error, report_id, "admin API request failed: add report note");
            FlashData::error("Failed to add the note")
        }
    };
    flash::redirect_with_flash(&back, flash, config.secure_cookies())
}

fn duplicate_report_id(value: &str) -> Option<&str> {
    let value = value.trim();
    let candidate = match value.split_once("/reports/") {
        Some((_, rest)) => rest.split(['/', '?', '#']).next().unwrap_or(""),
        None => value.trim_start_matches('#'),
    };
    is_snowflake(candidate).then_some(candidate)
}

const RESOLUTION_REQUIRED: &str = "Choose a resolution";
const OUTCOME_REQUIRED: &str = "Choose what happened to the reported content or account";
const DUPLICATE_OF_REQUIRED: &str = "Enter the ID or link of the report this one repeats";

async fn report_legal_hold(
    State(state): State<AppState>,
    auth: axum::Extension<AuthContext>,
    Path(report_id): Path<String>,
    request: Request,
) -> Response {
    let config = state.config();
    let base = &config.base_path;
    let back = format!("{base}/reports/{report_id}");
    let form: LegalHoldForm = match Form::from_request(request, &state).await {
        Ok(Form(f)) => f,
        Err(error) => {
            tracing::warn!(%error, report_id, "failed to parse report legal hold form");
            return flash::redirect_error(config, &back, "Invalid form data");
        }
    };
    let clearing = form.clear.is_some();
    let until = if clearing {
        None
    } else {
        match form.legal_hold_until.as_deref().and_then(legal_hold_date) {
            Some(date) if date < time::OffsetDateTime::now_utc().date() => {
                return flash::redirect_error(config, &back, LEGAL_HOLD_IN_PAST);
            }
            Some(date) => Some(legal_hold_end_of_day(date)),
            None => {
                return flash::redirect_error(config, &back, "Choose the date the hold ends");
            }
        }
    };
    let reason = clean_string(form.legal_hold_reason.as_deref().unwrap_or(""));
    if until.is_some() && reason.is_none() {
        return flash::redirect_error(config, &back, LEGAL_HOLD_NEEDS_REASON);
    }
    let client = AdminApiClient::new(state.http_client(), config, &auth.0.session);
    let result = client
        .set_report_legal_hold(&report_id, until.as_deref(), reason.as_deref())
        .await;
    let flash = match result {
        Ok(response) => match response.legal_hold_until {
            Some(until) => FlashData::success(format!(
                "Legal hold placed until {}",
                format_admin_timestamp(&until)
            )),
            None => FlashData::success("Legal hold cleared"),
        },
        Err(error) => {
            tracing::warn!(%error, report_id, "admin API request failed: set report legal hold");
            match error {
                ApiError::Http { status: 400, .. } => FlashData::error(legal_hold_refusal(&error)),
                _ => FlashData::error("Failed to update the legal hold"),
            }
        }
    };
    flash::redirect_with_flash(&back, flash, config.secure_cookies())
}

async fn report_delete(
    State(state): State<AppState>,
    auth: axum::Extension<AuthContext>,
    Path(report_id): Path<String>,
    request: Request,
) -> Response {
    let config = state.config();
    let base = &config.base_path;
    let back = format!("{base}/reports/{report_id}");
    let navigates = htmx::is_htmx_request(request.headers())
        && htmx::targets(request.headers(), "flash-container");
    let form: DeleteForm = match Form::from_request(request, &state).await {
        Ok(Form(f)) => f,
        Err(error) => {
            tracing::warn!(%error, report_id, "failed to parse report delete form");
            return flash::redirect_error(config, &back, "Invalid form data");
        }
    };
    if form.confirm.as_deref() != Some("true") {
        return flash::redirect_error(config, &back, DELETE_NEEDS_CONFIRMATION);
    }
    let audit_log_reason = clean_string(form.audit_log_reason.as_deref().unwrap_or(""));
    let client = AdminApiClient::new(state.http_client(), config, &auth.0.session);
    match client
        .delete_report(&report_id, audit_log_reason.as_deref())
        .await
    {
        Ok(()) => {
            let list = format!("{base}/reports");
            let flash = FlashData::success("Report deleted");
            if navigates {
                htmx::navigate_with_flash(&list, &flash, config.secure_cookies())
            } else {
                flash::redirect_with_flash(&list, flash, config.secure_cookies())
            }
        }
        Err(error) => {
            tracing::warn!(%error, report_id, "admin API request failed: delete report");
            let message = match error {
                ApiError::Http { status: 409, .. } => DELETE_REFUSED_HELD,
                ApiError::Http { status: 404, .. } => "The report no longer exists",
                _ => "Failed to delete the report",
            };
            flash::redirect_error(config, &back, message)
        }
    }
}

const DELETE_NEEDS_CONFIRMATION: &str = "Confirm that the report should be deleted";
const DELETE_REFUSED_HELD: &str =
    "The report is under a legal hold. Clear the hold before deleting it.";

const LEGAL_HOLD_IN_PAST: &str = "The hold must end in the future";
const LEGAL_HOLD_NEEDS_REASON: &str = "Give a reason for the hold";

fn legal_hold_date(date: &str) -> Option<time::Date> {
    let format = time::format_description::parse_borrowed::<2>("[year]-[month]-[day]").ok()?;
    time::Date::parse(date.trim(), &format).ok()
}

fn legal_hold_end_of_day(date: time::Date) -> String {
    format!("{date}T23:59:59.999Z")
}

fn legal_hold_refusal(error: &ApiError) -> &'static str {
    if error.has_field_error("legal_hold_reason") {
        LEGAL_HOLD_NEEDS_REASON
    } else {
        LEGAL_HOLD_IN_PAST
    }
}

fn decode_sort(sort: Option<&str>) -> (&'static str, &'static str) {
    match sort.unwrap_or("reportedAt_desc") {
        "reportedAt_asc" => ("reportedAt", "asc"),
        "createdAt_desc" => ("createdAt", "desc"),
        "createdAt_asc" => ("createdAt", "asc"),
        "resolvedAt_desc" => ("resolvedAt", "desc"),
        "resolvedAt_asc" => ("resolvedAt", "asc"),
        _ => ("reportedAt", "desc"),
    }
}
