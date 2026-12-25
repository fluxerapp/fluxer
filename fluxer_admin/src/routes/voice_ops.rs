// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::{
    acl,
    api::{
        client::{AdminApiClient, ApiResult},
        types::OpsJobResult,
    },
    middleware::{
        auth::AuthContext,
        csrf,
        flash::{self, FlashData},
    },
    state::AppState,
    templates::pages::voice_ops::{self as page, OpsTab, VoiceOpsPageParams},
    utils::forms::MultiValueForm,
};
use axum::{
    Router,
    extract::{Query, Request, State},
    response::{Html, IntoResponse, Redirect, Response},
    routing::{get, post},
};
use serde::Deserialize;
use time::{Duration, OffsetDateTime, format_description::well_known::Rfc3339};

use super::ActionQuery;

pub const OPS_PATH: &str = "/voice-operations";
pub const OPS_PREVIEW_PATH: &str = "/voice-operations/preview";

pub const SELECTOR_LISTS: &[(&str, &str)] = &[
    ("nodes", "Voice servers"),
    ("regions", "Regions"),
    ("pools", "Pools"),
    ("rooms", "Rooms"),
    ("guilds", "Communities"),
    ("channels", "Channels"),
    ("dm_calls", "Direct message calls"),
    ("users", "People"),
];
pub const EXCLUDE_LISTS: &[(&str, &str)] = &[
    ("nodes", "Leave out voice servers"),
    ("guilds", "Leave out communities"),
    ("users", "Leave out people"),
];
pub const WEIGHT_KEYS: &[(&str, &str)] = &[
    ("region", "Other region"),
    ("utilisation", "Use after the move"),
    ("class_headroom", "No headroom for priority calls"),
    ("pin_prefer", "Missed preferred pin"),
    ("build_mismatch", "Different build"),
    ("guild_spread", "Calls of the same community"),
    ("recent_moves", "Calls moved in recently"),
    ("rtt", "Distance in milliseconds"),
];
pub const PACE_KEYS: &[(&str, &str)] = &[
    ("source_room_moves", "Calls moving off one server at once"),
    ("target_room_moves", "Calls moving onto one server at once"),
    (
        "fleet_room_moves",
        "Calls moving at once across all servers",
    ),
    (
        "target_arrivals_per_second",
        "People arriving on one server each second",
    ),
    (
        "room_participant_moves",
        "People moving in one call at once",
    ),
    (
        "legacy_closes_per_second",
        "Older apps reconnected each second",
    ),
    ("keyframes_per_second", "Keyframe requests each second"),
    ("guild_rooms", "Calls of one community moving at once"),
];
pub const PIN_EXPIRY_CHOICES: &[(&str, i64)] = &[
    ("1h", 60 * 60),
    ("1d", 24 * 60 * 60),
    ("7d", 7 * 24 * 60 * 60),
    ("30d", 30 * 24 * 60 * 60),
];

#[derive(Deserialize, Default, Clone)]
pub struct VoiceOpsQuery {
    pub tab: Option<String>,
    pub job_id: Option<String>,
    pub state: Option<String>,
    pub kind: Option<String>,
    pub node: Option<String>,
    pub cursor: Option<String>,
    pub nodes: Option<String>,
    pub guilds: Option<String>,
    pub channels: Option<String>,
    pub dm_calls: Option<String>,
    pub users: Option<String>,
    pub rooms: Option<String>,
}

pub fn router() -> Router<AppState> {
    Router::new()
        .route(OPS_PATH, get(voice_ops_page).post(voice_ops_post))
        .route(OPS_PREVIEW_PATH, post(voice_ops_preview))
}

pub fn tab_visible(tab: OpsTab, acls: &[String]) -> bool {
    let has = |required: &str| acl::has_permission(acls, required);
    match tab {
        OpsTab::Nodes | OpsTab::Canary | OpsTab::Autobalance => has(acl::VOICE_OPS_NODE_LIST),
        OpsTab::Jobs => has(acl::VOICE_OPS_JOB_LIST),
        OpsTab::Move => has(acl::VOICE_OPS_MOVE_RUN),
        OpsTab::Pins => has(acl::VOICE_OPS_PIN_LIST),
    }
}

pub fn effective_tab(requested: Option<&str>, acls: &[String]) -> Option<OpsTab> {
    if let Some(tab) = requested.and_then(OpsTab::parse)
        && tab_visible(tab, acls)
    {
        return Some(tab);
    }
    OpsTab::ALL
        .iter()
        .copied()
        .find(|tab| tab_visible(*tab, acls))
}

fn split_list(form: &MultiValueForm, key: &str) -> Vec<String> {
    form.values(key)
        .iter()
        .flat_map(|value| value.split(|c: char| c == ',' || c.is_whitespace()))
        .map(str::trim)
        .filter(|value| !value.is_empty())
        .map(str::to_owned)
        .collect()
}

fn optional_int(
    form: &MultiValueForm,
    key: &str,
    label: &str,
    range: std::ops::RangeInclusive<i64>,
) -> Result<Option<i64>, String> {
    let Some(raw) = form.clean(key) else {
        return Ok(None);
    };
    let value = raw
        .parse::<i64>()
        .map_err(|_| format!("{label} must be a whole number"))?;
    if !range.contains(&value) {
        return Err(format!(
            "{label} must be from {} to {}",
            range.start(),
            range.end()
        ));
    }
    Ok(Some(value))
}

fn tri_state(form: &MultiValueForm, key: &str) -> Option<bool> {
    match form.clean(key).as_deref() {
        Some("yes") => Some(true),
        Some("no") => Some(false),
        _ => None,
    }
}

pub fn build_selector(form: &MultiValueForm) -> Result<serde_json::Value, String> {
    let mut selector = serde_json::Map::new();
    for (key, _) in SELECTOR_LISTS {
        let values = split_list(form, key);
        if !values.is_empty() {
            selector.insert((*key).into(), values.into());
        }
    }
    let narrows = !selector.is_empty();
    if let Some(class) = optional_int(form, "min_class", "Lowest class", 0..=4)? {
        selector.insert("min_class".into(), class.into());
    }
    if let Some(class) = optional_int(form, "max_class", "Highest class", 0..=4)? {
        selector.insert("max_class".into(), class.into());
    }
    if let Some(screen) = tri_state(form, "has_screen") {
        selector.insert("has_screen".into(), screen.into());
    }
    if let Some(video) = tri_state(form, "has_video") {
        selector.insert("has_video".into(), video.into());
    }
    if form.clean("client_mix").as_deref() == Some("seamless_only") {
        selector.insert("client_mix".into(), "seamless_only".into());
    }
    if let Some(fraction) = optional_int(form, "fraction", "Share", 1..=100)? {
        selector.insert("fraction".into(), fraction.into());
    }
    if let Some(max) = optional_int(form, "max_rooms", "Most calls", 1..=100_000)? {
        selector.insert("max_rooms".into(), max.into());
    }
    if let Some(max) = optional_int(form, "max_participants", "Most people", 1..=1_000_000)? {
        selector.insert("max_participants".into(), max.into());
    }
    let mut exclude = serde_json::Map::new();
    for (key, _) in EXCLUDE_LISTS {
        let values = split_list(form, &format!("exclude_{key}"));
        if !values.is_empty() {
            exclude.insert((*key).into(), values.into());
        }
    }
    if !exclude.is_empty() {
        selector.insert("exclude".into(), exclude.into());
    }
    if !narrows && form.clean("kind").as_deref() != Some("rebalance") {
        return Err(
            "Pick the calls to move: a server, community, channel, room or person".to_owned(),
        );
    }
    Ok(selector.into())
}

pub fn build_target(form: &MultiValueForm) -> Result<serde_json::Value, String> {
    let value = form.clean("target_value");
    match form.clean("target_kind").as_deref().unwrap_or("auto") {
        "nodes" => {
            let nodes = split_list(form, "target_value");
            if nodes.is_empty() {
                return Err("Name at least one voice server to move to".to_owned());
            }
            Ok(serde_json::json!({"nodes": nodes}))
        }
        "pool" => value
            .map(|pool| serde_json::json!({"pool": pool}))
            .ok_or_else(|| "Name the pool to move to".to_owned()),
        "region" => value
            .map(|region| serde_json::json!({"region": region}))
            .ok_or_else(|| "Name the region to move to".to_owned()),
        _ => Ok(if form.bool_value("allow_cross_region") {
            serde_json::json!({"auto": true, "allow_cross_region": true})
        } else {
            serde_json::json!({"auto": true})
        }),
    }
}

fn deadline_seconds(form: &MultiValueForm) -> Result<Option<i64>, String> {
    Ok(optional_int(form, "deadline_minutes", "Deadline", 1..=1440)?.map(|minutes| minutes * 60))
}

pub fn build_job_body(form: &MultiValueForm, dry_run: bool) -> Result<serde_json::Value, String> {
    let kind = form.clean("kind").unwrap_or_else(|| "move".to_owned());
    if !matches!(kind.as_str(), "move" | "rebalance" | "collapse") {
        return Err("Pick move, rebalance or gather".to_owned());
    }
    let mut body = serde_json::Map::new();
    body.insert("kind".into(), kind.clone().into());
    body.insert("selector".into(), build_selector(form)?);
    body.insert("target".into(), build_target(form)?);
    let granularity = if kind == "collapse" {
        "room".to_owned()
    } else {
        form.clean("granularity")
            .unwrap_or_else(|| "room".to_owned())
    };
    body.insert("granularity".into(), granularity.into());
    let mut options = serde_json::Map::new();
    if let Some(legacy) = form.clean("legacy") {
        options.insert("legacy".into(), legacy.into());
    }
    if let Some(deadline) = deadline_seconds(form)? {
        options.insert("deadline_s".into(), deadline.into());
        options.insert(
            "on_deadline".into(),
            form.clean("on_deadline")
                .unwrap_or_else(|| "rejoin".to_owned())
                .into(),
        );
    }
    if form.bool_value("follow") {
        options.insert("follow".into(), true.into());
    }
    if dry_run {
        options.insert("dry_run".into(), true.into());
    } else if let Some(action_id) = form.clean("action_id") {
        options.insert("action_id".into(), action_id.into());
    }
    body.insert("options".into(), options.into());
    if kind == "rebalance" {
        if let Some(max) = optional_int(form, "max_moves", "Most calls to move", 1..=1000)? {
            body.insert("max_moves".into(), max.into());
        }
        if let Some(band) = build_band(form)? {
            body.insert("band".into(), band);
        }
    }
    Ok(body.into())
}

fn build_band(form: &MultiValueForm) -> Result<Option<serde_json::Value>, String> {
    let mut band = serde_json::Map::new();
    if let Some(high) = optional_int(form, "band_high", "Busy above", 1..=100)? {
        band.insert("high".into(), high.into());
    }
    if let Some(low) = optional_int(form, "band_low", "Quiet below", 0..=99)? {
        band.insert("low".into(), low.into());
    }
    if let Some(spread) = optional_int(form, "band_spread", "Spread", 1..=100)? {
        band.insert("spread".into(), spread.into());
    }
    if let (Some(high), Some(low)) = (band.get("high"), band.get("low"))
        && low.as_i64() >= high.as_i64()
    {
        return Err("Quiet below must be under busy above".to_owned());
    }
    Ok((!band.is_empty()).then(|| band.into()))
}

pub fn build_drain_body(form: &MultiValueForm) -> Result<serde_json::Value, String> {
    let mode = form.clean("mode").unwrap_or_else(|| "wait".to_owned());
    let mut body = serde_json::Map::new();
    body.insert("mode".into(), mode.clone().into());
    if mode == "move" {
        body.insert("target".into(), build_drain_target(form)?);
    }
    if mode == "move"
        && let Some(deadline) = deadline_seconds(form)?
    {
        body.insert("deadline_s".into(), deadline.into());
        body.insert(
            "on_deadline".into(),
            form.clean("on_deadline")
                .unwrap_or_else(|| "rejoin".to_owned())
                .into(),
        );
    }
    if let Some(action_id) = form.clean("action_id") {
        body.insert("action_id".into(), action_id.into());
    }
    Ok(body.into())
}

fn build_drain_target(form: &MultiValueForm) -> Result<serde_json::Value, String> {
    match build_target(form)? {
        target if target.get("auto").is_some() => Ok(serde_json::json!({
            "auto": true,
            "allow_cross_region": form.bool_value("allow_cross_region"),
        })),
        target => Ok(target),
    }
}

pub fn build_pin_body(
    form: &MultiValueForm,
    now: OffsetDateTime,
) -> Result<serde_json::Value, String> {
    let kind = form
        .clean("subject_kind")
        .unwrap_or_else(|| "guild".to_owned());
    let id = form
        .clean("subject_id")
        .filter(|id| id.len() <= 20 && id.chars().all(|c| c.is_ascii_digit()))
        .ok_or_else(|| "Give the ID of the community, channel or call".to_owned())?;
    let target = match build_target(form)? {
        target if target.get("auto").is_some() => {
            return Err("A pin needs a voice server, pool or region".to_owned());
        }
        target => target,
    };
    let mut body = serde_json::json!({
        "subject": {"kind": kind, "id": id},
        "target": target,
        "mode": form.clean("pin_mode").unwrap_or_else(|| "prefer".to_owned()),
    });
    if form.bool_value("enforce_now") {
        body["enforce_now"] = true.into();
    }
    if let Some(expires_at) = expiry(form, now)? {
        body["expires_at"] = expires_at.into();
    }
    if let Some(note) = form.clean("note") {
        body["note"] = note.into();
    }
    Ok(body)
}

fn expiry(form: &MultiValueForm, now: OffsetDateTime) -> Result<Option<String>, String> {
    let Some(choice) = form.clean("expires_in") else {
        return Ok(None);
    };
    let seconds = PIN_EXPIRY_CHOICES
        .iter()
        .find(|(id, _)| *id == choice)
        .map(|(_, seconds)| *seconds)
        .ok_or_else(|| "Pick how long the pin lasts".to_owned())?;
    (now + Duration::seconds(seconds))
        .replace_nanosecond(0)
        .ok()
        .and_then(|at| at.format(&Rfc3339).ok())
        .map(Some)
        .ok_or_else(|| "Couldn't work out the expiry".to_owned())
}

pub fn build_canary_body(form: &MultiValueForm) -> Result<serde_json::Value, String> {
    let build = form
        .clean("build")
        .ok_or_else(|| "Name the build the canary runs".to_owned())?;
    let nodes = split_list(form, "canary_nodes");
    if nodes.is_empty() {
        return Err("Name at least one canary server".to_owned());
    }
    let weight = optional_int(form, "weight_percent", "Share of new calls", 0..=100)?.unwrap_or(5);
    let fell_back =
        optional_int(form, "fell_back_percent", "Fallback limit", 1..=100)?.unwrap_or(5);
    let failures = optional_int(form, "failure_percent", "Failure limit", 1..=100)?.unwrap_or(10);
    Ok(serde_json::json!({
        "build": build,
        "nodes": nodes,
        "weight_percent": weight,
        "fill_rooms": form.bool_value("fill_rooms"),
        "guard": {"fell_back_permille": fell_back * 10, "failure_permille": failures * 10},
    }))
}

pub fn build_autobalance_body(form: &MultiValueForm) -> Result<serde_json::Value, String> {
    let minutes = optional_int(form, "interval_minutes", "Interval", 1..=1440)?.unwrap_or(10);
    let mut body = serde_json::json!({
        "enabled": form.bool_value("enabled"),
        "interval_s": minutes * 60,
    });
    if let Some(max) = optional_int(form, "max_moves", "Most calls to move", 1..=1000)? {
        body["max_moves"] = max.into();
    }
    if let Some(band) = build_band(form)? {
        body["band"] = band;
    }
    let regions = split_list(form, "scope_regions");
    let pools = split_list(form, "scope_pools");
    if !regions.is_empty() || !pools.is_empty() {
        let mut scope = serde_json::Map::new();
        if !regions.is_empty() {
            scope.insert("regions".into(), regions.into());
        }
        if !pools.is_empty() {
            scope.insert("pools".into(), pools.into());
        }
        body["scope"] = scope.into();
    }
    Ok(body)
}

fn number_map(
    form: &MultiValueForm,
    keys: &[(&str, &str)],
    range: std::ops::RangeInclusive<i64>,
) -> Result<serde_json::Value, String> {
    let mut body = serde_json::Map::new();
    for (key, label) in keys {
        if let Some(value) = optional_int(form, key, label, range.clone())? {
            body.insert((*key).into(), value.into());
        }
    }
    Ok(body.into())
}

pub fn build_weights_body(form: &MultiValueForm) -> Result<serde_json::Value, String> {
    number_map(form, WEIGHT_KEYS, 0..=1_000_000)
}

pub fn build_pace_body(form: &MultiValueForm) -> Result<serde_json::Value, String> {
    number_map(form, PACE_KEYS, 1..=400)
}

pub fn build_moves_body(form: &MultiValueForm) -> Result<serde_json::Value, String> {
    match form.clean("moves").as_deref() {
        Some("on") => Ok(serde_json::json!({"enabled": true})),
        Some("off") => Ok(serde_json::json!({"enabled": false})),
        _ => Err("Pick on or off".to_owned()),
    }
}

pub fn evacuate_flash(server_id: &str, outcome: &str) -> FlashData {
    match outcome {
        "evacuating" => {
            FlashData::success(format!("{server_id} is closing its calls and stopping"))
        }
        "unsupported" => FlashData::error(format!(
            "{server_id} runs a build without the evacuate call, stop it on the host"
        )),
        _ => FlashData::error(format!("{server_id} did not answer the evacuate call")),
    }
}

fn reason(form: &MultiValueForm) -> Result<String, String> {
    form.clean("audit_log_reason")
        .ok_or_else(|| "An audit log reason is required".to_owned())
}

pub fn page_url(base: &str, tab: OpsTab, extra: &[(&str, &str)]) -> String {
    let mut url = format!("{base}{OPS_PATH}?tab={}", tab.id());
    for (key, value) in extra {
        if !value.is_empty() {
            url.push('&');
            url.push_str(key);
            url.push('=');
            url.push_str(&urlencoding::encode(value));
        }
    }
    url
}

fn error_text<T>(result: &ApiResult<T>) -> Option<String> {
    result.as_ref().err().map(|error| error.to_string())
}

pub fn new_action_id() -> String {
    format!("panel_{:016x}", rand::random::<u64>())
}

async fn voice_ops_page(
    State(state): State<AppState>,
    auth: axum::Extension<AuthContext>,
    Query(query): Query<VoiceOpsQuery>,
    request: Request,
) -> Response {
    let config = state.config();
    let acls = auth.0.acls();
    let csrf_token = csrf::get_csrf_token(&request);
    let Some(tab) = effective_tab(query.tab.as_deref(), acls) else {
        return Html(page::no_access_page(config, &auth.0).into_string()).into_response();
    };
    let client = AdminApiClient::new(state.http_client(), config, &auth.0.session);
    let mut params = VoiceOpsPageParams::new(tab, &csrf_token, &query);
    match tab {
        OpsTab::Nodes => {
            let nodes = client.list_voice_ops_nodes().await;
            params.error = error_text(&nodes);
            params.nodes = nodes.ok();
            params.action_id = new_action_id();
        }
        OpsTab::Jobs => {
            if let Some(job_id) = query.job_id.as_deref().filter(|id| !id.is_empty()) {
                let job = client.get_voice_ops_job(job_id).await;
                params.error = error_text(&job);
                params.job = job.ok().map(|envelope| envelope.job);
                params.job_rooms = client.list_voice_ops_job_rooms(job_id).await.ok();
            } else {
                let filters = [
                    ("state", query.state.clone().unwrap_or_default()),
                    ("kind", query.kind.clone().unwrap_or_default()),
                    ("node", query.node.clone().unwrap_or_default()),
                    ("cursor", query.cursor.clone().unwrap_or_default()),
                ];
                let jobs = client.list_voice_ops_jobs(&filters).await;
                params.error = error_text(&jobs);
                params.jobs = jobs.ok();
            }
        }
        OpsTab::Move => {
            params.nodes = client.list_voice_ops_nodes().await.ok();
            params.action_id = new_action_id();
        }
        OpsTab::Pins => {
            let pins = client.list_voice_ops_pins().await;
            params.error = error_text(&pins);
            params.pins = pins.ok();
        }
        OpsTab::Canary => {
            let canary = client.get_voice_ops_canary().await;
            params.error = error_text(&canary);
            params.canary = canary.ok();
            params.nodes = client.list_voice_ops_nodes().await.ok();
        }
        OpsTab::Autobalance => {
            let policy = client.get_voice_ops_autobalance().await;
            params.error = error_text(&policy);
            params.autobalance = policy.ok();
        }
    }
    Html(page::voice_ops_page(config, &auth.0, &params).into_string()).into_response()
}

async fn voice_ops_preview(
    State(state): State<AppState>,
    auth: axum::Extension<AuthContext>,
    request: Request,
) -> Response {
    let config = state.config();
    if !acl::has_permission(auth.0.acls(), acl::VOICE_OPS_MOVE_RUN) {
        return Html(page::preview_fragment(&Err("You can't plan moves".to_owned())).into_string())
            .into_response();
    }
    let Some(form) = MultiValueForm::from_request(request).await else {
        return Html(
            page::preview_fragment(&Err("The form didn't arrive".to_owned())).into_string(),
        )
        .into_response();
    };
    let client = AdminApiClient::new(state.http_client(), config, &auth.0.session);
    let preview = match build_job_body(&form, true) {
        Ok(body) => client
            .create_voice_ops_job(&body, "Preview from the voice operations page")
            .await
            .map_err(|error| error.to_string()),
        Err(error) => Err(error),
    };
    Html(page::preview_fragment(&preview).into_string()).into_response()
}

fn job_flash(verb: &str, result: &OpsJobResult) -> FlashData {
    match (&result.job, result.existing) {
        (Some(job), true) => {
            FlashData::info(format!("This was already started as job {}", job.job_id))
        }
        (Some(job), false) => FlashData::success(format!("{verb} as job {}", job.job_id)),
        (None, _) => FlashData::info("There was nothing to move"),
    }
}

async fn voice_ops_post(
    State(state): State<AppState>,
    auth: axum::Extension<AuthContext>,
    Query(action_query): Query<ActionQuery>,
    request: Request,
) -> Response {
    let config = state.config();
    let base = config.base_path.clone();
    let Some(form) = MultiValueForm::from_request(request).await else {
        return Redirect::to(&format!("{base}{OPS_PATH}")).into_response();
    };
    let client = AdminApiClient::new(state.http_client(), config, &auth.0.session);
    let action = action_query.action.as_deref().unwrap_or("");
    let secure = config.secure_cookies();
    let server_id = form.clean("server_id").unwrap_or_default();
    let job_id = form.clean("job_id").unwrap_or_default();
    let reason = match reason(&form) {
        Ok(reason) => reason,
        Err(error) => {
            return flash::redirect_with_flash(
                &format!("{base}{OPS_PATH}"),
                FlashData::error(error),
                secure,
            );
        }
    };
    let (target, outcome) = match action {
        "node_state" => {
            let body = serde_json::json!({"state": form.clean("state").unwrap_or_default()});
            let outcome = client
                .update_voice_ops_node(&server_id, &body, &reason)
                .await
                .map(|envelope| {
                    FlashData::success(format!(
                        "{} is now {}",
                        envelope.node.server_id,
                        page::state_label(&envelope.node.admin_state)
                    ))
                })
                .unwrap_or_else(|error| {
                    FlashData::error(format!("Couldn't change the server: {error}"))
                });
            (page_url(&base, OpsTab::Nodes, &[]), outcome)
        }
        "drain" => {
            let outcome = match build_drain_body(&form) {
                Ok(body) => client
                    .drain_voice_ops_node(&server_id, &body, &reason)
                    .await
                    .map(|result| job_flash("Drain started", &result))
                    .unwrap_or_else(|error| FlashData::error(format!("Couldn't drain: {error}"))),
                Err(error) => FlashData::error(error),
            };
            (page_url(&base, OpsTab::Nodes, &[]), outcome)
        }
        "evacuate" => {
            let outcome = client
                .evacuate_voice_ops_node(&server_id, &reason)
                .await
                .map(|result| evacuate_flash(&result.server_id, &result.outcome))
                .unwrap_or_else(|error| FlashData::error(format!("Couldn't evacuate: {error}")));
            (page_url(&base, OpsTab::Nodes, &[]), outcome)
        }
        "moves" => {
            let outcome = match build_moves_body(&form) {
                Ok(body) => client
                    .put_voice_ops_moves(&body, &reason)
                    .await
                    .map(|result| {
                        FlashData::success(if result.moves_enabled {
                            "Moving calls is on"
                        } else {
                            "Moving calls is off"
                        })
                    })
                    .unwrap_or_else(|error| {
                        FlashData::error(format!("Couldn't change moving calls: {error}"))
                    }),
                Err(error) => FlashData::error(error),
            };
            (page_url(&base, OpsTab::Nodes, &[]), outcome)
        }
        "undrain" => {
            let mut body = serde_json::json!({});
            if let Some(rebalance) = form.clean("rebalance") {
                body["rebalance"] = rebalance.into();
            }
            let outcome = client
                .undrain_voice_ops_node(&server_id, &body, &reason)
                .await
                .map(|result| match result.job {
                    Some(job) => FlashData::success(format!(
                        "{server_id} is active again and job {} fills it",
                        job.job_id
                    )),
                    None => FlashData::success(format!("{server_id} is active again")),
                })
                .unwrap_or_else(|error| FlashData::error(format!("Couldn't undrain: {error}")));
            (page_url(&base, OpsTab::Nodes, &[]), outcome)
        }
        "start_move" => match build_job_body(&form, false) {
            Ok(body) => match client.create_voice_ops_job(&body, &reason).await {
                Ok(result) => {
                    let target = result.job.as_ref().map_or_else(
                        || page_url(&base, OpsTab::Jobs, &[]),
                        |job| page_url(&base, OpsTab::Jobs, &[("job_id", &job.job_id)]),
                    );
                    (target, job_flash("Move started", &result))
                }
                Err(error) => (
                    page_url(&base, OpsTab::Move, &[]),
                    FlashData::error(format!("Couldn't start the move: {error}")),
                ),
            },
            Err(error) => (page_url(&base, OpsTab::Move, &[]), FlashData::error(error)),
        },
        "job_control" => {
            let control = form.clean("control").unwrap_or_default();
            let body = match control.as_str() {
                "cancel" => serde_json::json!({"finish_in_flight": !form.bool_value("stop_now")}),
                "revert" => serde_json::json!({"action_id": format!("revert_{job_id}")}),
                _ => serde_json::json!({}),
            };
            let outcome = client
                .control_voice_ops_job(&job_id, &control, &body, &reason)
                .await
                .map(|_| FlashData::success(page::control_done(&control)))
                .unwrap_or_else(|error| FlashData::error(format!("Couldn't do that: {error}")));
            (
                page_url(&base, OpsTab::Jobs, &[("job_id", &job_id)]),
                outcome,
            )
        }
        "create_pin" => {
            let outcome = match build_pin_body(&form, OffsetDateTime::now_utc()) {
                Ok(body) => client
                    .create_voice_ops_pin(&body, &reason)
                    .await
                    .map(|saved| match (saved.job, saved.job_error) {
                        (Some(job), _) => FlashData::success(format!(
                            "Pin saved, and job {} moves the calls that break it",
                            job.job_id
                        )),
                        (None, Some(error)) => FlashData::info(format!(
                            "Pin saved, but live calls weren't moved: {error}"
                        )),
                        (None, None) => FlashData::success("Pin saved"),
                    })
                    .unwrap_or_else(|error| {
                        FlashData::error(format!("Couldn't save the pin: {error}"))
                    }),
                Err(error) => FlashData::error(error),
            };
            (page_url(&base, OpsTab::Pins, &[]), outcome)
        }
        "update_pin" => {
            let rule_id = form.clean("rule_id").unwrap_or_default();
            let version = form
                .clean("version")
                .and_then(|v| v.parse::<i64>().ok())
                .unwrap_or(0);
            let body = serde_json::json!({
                "version": version,
                "mode": form.clean("pin_mode").unwrap_or_else(|| "prefer".to_owned()),
            });
            let outcome = client
                .update_voice_ops_pin(&rule_id, &body, &reason)
                .await
                .map(|_| FlashData::success("Pin saved"))
                .unwrap_or_else(|error| {
                    FlashData::error(format!("Couldn't save the pin: {error}"))
                });
            (page_url(&base, OpsTab::Pins, &[]), outcome)
        }
        "delete_pin" => {
            let rule_id = form.clean("rule_id").unwrap_or_default();
            let version = form
                .clean("version")
                .and_then(|v| v.parse::<i64>().ok())
                .unwrap_or(0);
            let outcome = client
                .delete_voice_ops_pin(&rule_id, version, &reason)
                .await
                .map(|_| FlashData::success("Pin deleted"))
                .unwrap_or_else(|error| {
                    FlashData::error(format!("Couldn't delete the pin: {error}"))
                });
            (page_url(&base, OpsTab::Pins, &[]), outcome)
        }
        "weights" => {
            let outcome = match build_weights_body(&form) {
                Ok(body) => client
                    .put_voice_ops_weights(&body, &reason)
                    .await
                    .map(|_| FlashData::success("Weights saved"))
                    .unwrap_or_else(|error| {
                        FlashData::error(format!("Couldn't save the weights: {error}"))
                    }),
                Err(error) => FlashData::error(error),
            };
            (page_url(&base, OpsTab::Pins, &[]), outcome)
        }
        "set_canary" => {
            let outcome = match build_canary_body(&form) {
                Ok(body) => client
                    .put_voice_ops_canary(&body, &reason)
                    .await
                    .map(|_| FlashData::success("Canary saved"))
                    .unwrap_or_else(|error| {
                        FlashData::error(format!("Couldn't save the canary: {error}"))
                    }),
                Err(error) => FlashData::error(error),
            };
            (page_url(&base, OpsTab::Canary, &[]), outcome)
        }
        "promote_canary" | "abort_canary" => {
            let verb = if action == "promote_canary" {
                "promote"
            } else {
                "abort"
            };
            let outcome = client
                .end_voice_ops_canary(verb, &reason)
                .await
                .map(|_| {
                    FlashData::success(if verb == "promote" {
                        "Canary promoted"
                    } else {
                        "Canary stopped and its servers are draining"
                    })
                })
                .unwrap_or_else(|error| FlashData::error(format!("Couldn't do that: {error}")));
            (page_url(&base, OpsTab::Canary, &[]), outcome)
        }
        "autobalance" => {
            let outcome = match build_autobalance_body(&form) {
                Ok(body) => client
                    .put_voice_ops_autobalance(&body, &reason)
                    .await
                    .map(|_| FlashData::success("Automatic balance saved"))
                    .unwrap_or_else(|error| {
                        FlashData::error(format!("Couldn't save the policy: {error}"))
                    }),
                Err(error) => FlashData::error(error),
            };
            (page_url(&base, OpsTab::Autobalance, &[]), outcome)
        }
        "pace_limits" => {
            let outcome = match build_pace_body(&form) {
                Ok(body) => client
                    .put_voice_ops_pace_limits(&body, &reason)
                    .await
                    .map(|_| FlashData::success("Pace limits saved"))
                    .unwrap_or_else(|error| {
                        FlashData::error(format!("Couldn't save the pace limits: {error}"))
                    }),
                Err(error) => FlashData::error(error),
            };
            (page_url(&base, OpsTab::Autobalance, &[]), outcome)
        }
        _ => (
            page_url(&base, OpsTab::Nodes, &[]),
            FlashData::error("Unknown action"),
        ),
    };
    flash::redirect_with_flash(&target, outcome, secure)
}
