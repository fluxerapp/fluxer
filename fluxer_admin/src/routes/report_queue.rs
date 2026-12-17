// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;

use crate::{
    api::{
        client::{AdminApiClient, ApiResult},
        reports::SearchReportsParams,
        types::{ReportEntry, ReportReasonEntry},
    },
    middleware::{
        auth::AuthContext,
        flash::{self, FlashData},
        htmx,
    },
    routes::auth::extract_cookie,
    session::cookie_name,
    state::AppState,
    templates::components::report_category::{
        DEFAULT_QUEUE_SKIP_TOPICS, QUEUE_SKIP_TOPICS, queue_skips_report, report_queue_next_href,
    },
    utils::{forms::MultiValueForm, snowflake::is_snowflake, timestamps::admin_timestamp_unix},
};
use axum::{
    Router,
    body::Bytes,
    extract::{Path, State},
    http::{HeaderMap, HeaderValue, header},
    response::{IntoResponse, Redirect, Response},
    routing::{get, post},
};
use tokio::task::JoinSet;

const QUEUE_SKIP_COOKIE: &str = "admin_report_queue_skip";
const QUEUE_SEEN_COOKIE: &str = "admin_report_queue_seen";
const QUEUE_SKIP_NONE: &str = "none";
const QUEUE_SEEN_MAX: usize = 150;
const PRIORITY_BATCH: u32 = 50;
const PAGE_SIZE: u32 = 100;
const MAX_PAGES: u32 = 10;

pub fn router() -> Router<AppState> {
    Router::new()
        .route("/reports/queue/start", get(queue_start))
        .route("/reports/queue/next", get(queue_next))
        .route("/reports/queue/settings", post(queue_settings))
        .route("/reports/{report_id}/queue-skip", post(queue_skip))
}

pub fn queue_skip_topics(headers: &HeaderMap, secure: bool) -> Vec<String> {
    match extract_cookie(headers, QUEUE_SKIP_COOKIE, secure).as_deref() {
        None => DEFAULT_QUEUE_SKIP_TOPICS
            .iter()
            .map(|key| (*key).to_owned())
            .collect(),
        Some(value) => known_topics(value.split('.')),
    }
}

fn known_topics<'a>(keys: impl Iterator<Item = &'a str>) -> Vec<String> {
    let keys: Vec<&str> = keys.collect();
    QUEUE_SKIP_TOPICS
        .iter()
        .filter(|topic| keys.contains(&topic.key))
        .map(|topic| topic.key.to_owned())
        .collect()
}

fn seen_reports(headers: &HeaderMap, secure: bool) -> Vec<String> {
    extract_cookie(headers, QUEUE_SEEN_COOKIE, secure)
        .map(|value| {
            value
                .split('.')
                .filter(|id| is_snowflake(id))
                .map(str::to_owned)
                .collect()
        })
        .unwrap_or_default()
}

fn set_cookie(
    response: &mut Response,
    name: &str,
    value: &str,
    max_age: Option<u32>,
    secure: bool,
) {
    let secure_flag = if secure { "; Secure" } else { "" };
    let max_age = max_age.map_or_else(String::new, |seconds| format!("; Max-Age={seconds}"));
    let cookie = format!(
        "{}={value}; Path=/; HttpOnly; SameSite=Lax{max_age}{secure_flag}",
        cookie_name(name, secure)
    );
    if let Ok(value) = HeaderValue::from_str(&cookie) {
        response.headers_mut().append(header::SET_COOKIE, value);
    }
}

fn go(headers: &HeaderMap, url: &str, flash: FlashData, secure: bool) -> Response {
    if htmx::is_htmx_request(headers) {
        htmx::navigate_with_flash(url, &flash, secure)
    } else {
        flash::redirect_with_flash(url, flash, secure)
    }
}

async fn queue_start(State(state): State<AppState>) -> Response {
    let config = state.config();
    let mut response = Redirect::to(&report_queue_next_href(&config.base_path)).into_response();
    set_cookie(
        &mut response,
        QUEUE_SEEN_COOKIE,
        "",
        Some(0),
        config.secure_cookies(),
    );
    response
}

async fn queue_next(
    State(state): State<AppState>,
    headers: HeaderMap,
    auth: axum::Extension<AuthContext>,
) -> Response {
    let config = state.config();
    let base = &config.base_path;
    let secure = config.secure_cookies();
    let list = format!("{base}/reports");
    let Some(me) = auth.0.admin_user.as_ref().map(|admin| admin.id.clone()) else {
        return flash::redirect_error(config, &list, "Sign in again to use the report queue");
    };
    let skipped = queue_skip_topics(&headers, secure);
    let seen = seen_reports(&headers, secure);
    let client = Arc::new(AdminApiClient::new(
        state.http_client(),
        config,
        &auth.0.session,
    ));
    let reasons = state.report_reasons(&client).await.unwrap_or_default();
    let queue = Queue {
        skipped: &skipped,
        seen: &seen,
        me: &me,
    };
    match queue.next_report(&client, &reasons).await {
        Ok(Some(report_id)) => {
            Redirect::to(&format!("{base}/reports/{report_id}?queue=1")).into_response()
        }
        Ok(None) => flash::redirect_with_flash(
            &list,
            FlashData::info(
                "No reports are left in your queue. It leaves out the topics you skip, the reports you skipped and reports someone else is reviewing.",
            ),
            secure,
        ),
        Err(error) => {
            tracing::warn!(%error, "admin API request failed: next report in queue");
            flash::redirect_error(config, &list, "Failed to load the next report")
        }
    }
}

struct Queue<'a> {
    skipped: &'a [String],
    seen: &'a [String],
    me: &'a str,
}

impl Queue<'_> {
    fn eligible(&self, report: &ReportEntry) -> bool {
        report.status == 0
            && !self.seen.contains(&report.report_id)
            && !queue_skips_report(self.skipped, report)
            && report
                .review_claim
                .as_ref()
                .is_none_or(|claim| claim.admin_user_id == self.me)
    }

    async fn next_report(
        &self,
        client: &Arc<AdminApiClient>,
        reasons: &[ReportReasonEntry],
    ) -> ApiResult<Option<String>> {
        let mut searches = JoinSet::new();
        for reason in reasons.iter().filter(|reason| reason.highest_priority) {
            let client = client.clone();
            let key = reason.key.clone();
            searches.spawn(async move {
                client
                    .search_reports(&SearchReportsParams {
                        status: Some(0),
                        reason: Some(&key),
                        sort_by: Some("reportedAt"),
                        sort_order: Some("asc"),
                        limit: PRIORITY_BATCH,
                        ..Default::default()
                    })
                    .await
            });
        }
        let mut priority = Vec::new();
        while let Some(joined) = searches.join_next().await {
            match joined {
                Ok(Ok(page)) => priority.extend(
                    page.reports
                        .into_iter()
                        .filter(|report| self.eligible(report)),
                ),
                Ok(Err(error)) => {
                    tracing::warn!(%error, "admin API request failed: priority reports for queue")
                }
                Err(error) => tracing::warn!(%error, "priority report search for queue failed"),
            }
        }
        priority.sort_by_key(|report| admin_timestamp_unix(&report.reported_at));
        if let Some(report_id) = self.claim_first(client, &priority).await {
            return Ok(Some(report_id));
        }
        for page in 0..MAX_PAGES {
            let result = client
                .search_reports(&SearchReportsParams {
                    status: Some(0),
                    sort_by: Some("reportedAt"),
                    sort_order: Some("asc"),
                    limit: PAGE_SIZE,
                    offset: u64::from(page * PAGE_SIZE),
                    ..Default::default()
                })
                .await?;
            let candidates: Vec<ReportEntry> = result
                .reports
                .into_iter()
                .filter(|report| self.eligible(report))
                .collect();
            if let Some(report_id) = self.claim_first(client, &candidates).await {
                return Ok(Some(report_id));
            }
            if u64::from((page + 1) * PAGE_SIZE) >= result.total {
                break;
            }
        }
        Ok(None)
    }

    async fn claim_first(
        &self,
        client: &AdminApiClient,
        candidates: &[ReportEntry],
    ) -> Option<String> {
        for report in candidates {
            match client.claim_report_review(&report.report_id).await {
                Ok(claim) if claim.admin_user_id == self.me => {
                    return Some(report.report_id.clone());
                }
                Ok(_) => {}
                Err(error) => {
                    tracing::warn!(%error, report_id = %report.report_id, "admin API request failed: claim report review");
                }
            }
        }
        None
    }
}

async fn queue_skip(
    State(state): State<AppState>,
    headers: HeaderMap,
    auth: axum::Extension<AuthContext>,
    Path(report_id): Path<String>,
) -> Response {
    let config = state.config();
    let secure = config.secure_cookies();
    if !is_snowflake(&report_id) {
        return flash::redirect_error(
            config,
            &format!("{}/reports", config.base_path),
            "Unknown report",
        );
    }
    let client = AdminApiClient::new(state.http_client(), config, &auth.0.session);
    if let Err(error) = client.release_report_review(&report_id).await {
        tracing::warn!(%error, report_id, "admin API request failed: release report review");
    }
    let mut seen = seen_reports(&headers, secure);
    seen.retain(|id| *id != report_id);
    seen.push(report_id);
    let keep_from = seen.len().saturating_sub(QUEUE_SEEN_MAX);
    let mut response = go(
        &headers,
        &report_queue_next_href(&config.base_path),
        FlashData::info("Skipped for now. The report stays pending."),
        secure,
    );
    set_cookie(
        &mut response,
        QUEUE_SEEN_COOKIE,
        &seen[keep_from..].join("."),
        None,
        secure,
    );
    response
}

async fn queue_settings(
    State(state): State<AppState>,
    headers: HeaderMap,
    body: Bytes,
) -> Response {
    let config = state.config();
    let secure = config.secure_cookies();
    let form = MultiValueForm::parse(&body);
    let skipped = known_topics(form.values("skip").iter().map(String::as_str));
    let value = if skipped.is_empty() {
        QUEUE_SKIP_NONE.to_owned()
    } else {
        skipped.join(".")
    };
    let mut response = go(
        &headers,
        &format!("{}/reports", config.base_path),
        FlashData::success("Queue settings saved"),
        secure,
    );
    set_cookie(
        &mut response,
        QUEUE_SKIP_COOKIE,
        &value,
        Some(31_536_000),
        secure,
    );
    response
}
