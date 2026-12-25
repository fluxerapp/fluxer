// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::{
    acl,
    api::{
        client::{AdminApiClient, ApiResult},
        types::{QosModeReport, QosPreview},
    },
    middleware::{
        auth::AuthContext,
        csrf,
        flash::{self, FlashData},
    },
    state::AppState,
    templates::pages::voice_qos::{
        self as page, LiveView, QosTab, RuleFormPrefill, VoiceQosPageParams,
    },
    utils::forms::MultiValueForm,
};
use axum::{
    Router,
    extract::{Query, Request, State},
    response::{Html, IntoResponse, Redirect, Response},
    routing::get,
};
use serde::Deserialize;
use time::{Duration, OffsetDateTime, format_description::well_known::Rfc3339};

use super::ActionQuery;

pub const QOS_PATH: &str = "/voice-quality";

pub const NUMERIC_FIELDS: &[&str] = &[
    "screen_max_bitrate_bps",
    "screen_max_framerate",
    "screen_max_pixels",
    "screen_max_long_edge",
    "screen_max_layers",
    "camera_max_bitrate_bps",
    "camera_max_framerate",
    "camera_max_pixels",
    "camera_max_long_edge",
    "camera_max_layers",
    "mic_max_bitrate_bps",
    "screen_audio_max_bitrate_bps",
    "egress_max_bps",
    "room_video_ceiling_bps",
    "room_egress_budget_bps",
    "room_ingress_budget_bps",
];

pub const SOURCES: &[&str] = &["screen", "camera", "mic", "screen_audio"];
pub const AUDIO_FIELDS: &[&str] = &["mic_max_bitrate_bps", "screen_audio_max_bitrate_bps"];
pub const EXEMPT_CAPS: &[&str] = &["load", "room"];
pub const EXPIRY_CHOICES: &[(&str, i64)] = &[
    ("10m", 10 * 60),
    ("1h", 60 * 60),
    ("1d", 24 * 60 * 60),
    ("7d", 7 * 24 * 60 * 60),
    ("30d", 30 * 24 * 60 * 60),
    ("365d", 365 * 24 * 60 * 60),
];

#[derive(Deserialize, Default)]
pub struct VoiceQosQuery {
    pub tab: Option<String>,
    pub subject: Option<String>,
    pub scope: Option<String>,
    pub effect: Option<String>,
    pub active: Option<String>,
    pub cursor: Option<String>,
    pub rule_id: Option<String>,
    pub user_id: Option<String>,
    pub guild_id: Option<String>,
    pub channel_id: Option<String>,
    pub room: Option<String>,
    pub server_id: Option<String>,
    pub tier: Option<String>,
    pub min_class: Option<String>,
    pub include_dm: Option<String>,
    pub since: Option<String>,
    pub preset: Option<String>,
}

pub fn router() -> Router<AppState> {
    Router::new().route(QOS_PATH, get(voice_qos_page).post(voice_qos_post))
}

fn non_empty(value: Option<&String>) -> String {
    value.map(|v| v.trim().to_owned()).unwrap_or_default()
}

pub fn tab_visible(tab: QosTab, acls: &[String]) -> bool {
    match tab {
        QosTab::Rules | QosTab::Explain => acl::has_permission(acls, acl::VOICE_QOS_RULE_LIST),
        QosTab::Profile => acl::has_permission(acls, acl::VOICE_QOS_PROFILE_LIST),
        QosTab::Live | QosTab::Premium | QosTab::Events => {
            acl::has_permission(acls, acl::VOICE_QOS_LIVE_LIST)
        }
        QosTab::Nodes => acl::has_permission(acls, acl::VOICE_QOS_NODE_LIST),
    }
}

pub fn effective_tab(requested: Option<&str>, acls: &[String]) -> Option<QosTab> {
    let wanted = requested.and_then(QosTab::parse);
    if let Some(tab) = wanted
        && tab_visible(tab, acls)
    {
        return Some(tab);
    }
    QosTab::ALL
        .iter()
        .copied()
        .find(|tab| tab_visible(*tab, acls))
}

pub fn rule_prefill(query: &VoiceQosQuery) -> RuleFormPrefill {
    let subject = non_empty(query.subject.as_ref());
    let scope = non_empty(query.scope.as_ref());
    match query.preset.as_deref() {
        Some("cap_stream") => RuleFormPrefill {
            subject,
            scope,
            effect: "cap".to_owned(),
            expires_in: "10m".to_owned(),
            deny: Vec::new(),
            public_reason: "staff".to_owned(),
            fields: vec![("screen_max_bitrate_bps".to_owned(), "2500".to_owned())],
        },
        Some("stop_stream") => RuleFormPrefill {
            subject,
            scope,
            effect: "cap".to_owned(),
            expires_in: "10m".to_owned(),
            deny: vec!["screen".to_owned()],
            public_reason: "staff".to_owned(),
            fields: Vec::new(),
        },
        _ => RuleFormPrefill {
            subject,
            scope: if scope.is_empty() {
                "global".to_owned()
            } else {
                scope
            },
            effect: "cap".to_owned(),
            expires_in: String::new(),
            deny: Vec::new(),
            public_reason: "staff".to_owned(),
            fields: Vec::new(),
        },
    }
}

pub fn is_bitrate_field(field: &str) -> bool {
    field.ends_with("_bps")
}

pub fn form_field_name(field: &str) -> String {
    if is_bitrate_field(field) {
        format!("{}_kbps", field.trim_end_matches("_bps"))
    } else {
        field.to_owned()
    }
}

fn parse_field_value(field: &str, raw: &str) -> Result<i64, String> {
    let value = raw
        .trim()
        .parse::<i64>()
        .map_err(|_| format!("{field} must be a whole number"))?;
    if value < 0 {
        return Err(format!("{field} can't be negative"));
    }
    Ok(if is_bitrate_field(field) {
        value.saturating_mul(1000)
    } else {
        value
    })
}

pub fn build_fields(form: &MultiValueForm) -> Result<serde_json::Value, String> {
    let mut fields = serde_json::Map::new();
    if let Some(class) = form.clean("class") {
        let class = class
            .parse::<i64>()
            .ok()
            .filter(|class| (0..=4).contains(class))
            .ok_or_else(|| "Class must be 0 to 4".to_owned())?;
        fields.insert("class".into(), class.into());
    }
    for field in NUMERIC_FIELDS {
        if let Some(raw) = form.clean(&form_field_name(field)) {
            fields.insert((*field).into(), parse_field_value(field, &raw)?.into());
        }
    }
    let deny: Vec<String> = form
        .list_values_any(&["deny[]", "deny"])
        .into_iter()
        .filter(|source| SOURCES.contains(&source.as_str()))
        .collect();
    if !deny.is_empty() {
        fields.insert("deny".into(), deny.into());
    }
    for key in ["resolution_trust", "default_mode"] {
        if let Some(value) = form.clean(key) {
            let name = if key == "default_mode" { "mode" } else { key };
            fields.insert(name.into(), value.into());
        }
    }
    Ok(serde_json::Value::Object(fields))
}

pub fn expiry_from_form(form: &MultiValueForm, now: OffsetDateTime) -> Option<String> {
    let choice = form.clean("expires_in")?;
    let seconds = EXPIRY_CHOICES
        .iter()
        .find(|(key, _)| *key == choice)
        .map(|(_, seconds)| *seconds)?;
    (now + Duration::seconds(seconds)).format(&Rfc3339).ok()
}

pub fn parse_target(raw: &str, bare: &str, kinds: &[&str]) -> Result<serde_json::Value, String> {
    let raw = raw.trim();
    if raw == bare {
        return Ok(serde_json::json!({"kind": bare}));
    }
    let (kind, id) = raw
        .split_once(':')
        .ok_or_else(|| format!("Write {bare} or kind:ID, not {raw}"))?;
    if !kinds.contains(&kind) || id.is_empty() || !id.bytes().all(|byte| byte.is_ascii_digit()) {
        return Err(format!(
            "Write {bare} or kind:ID with kind {}, not {raw}",
            kinds.join(", ")
        ));
    }
    Ok(serde_json::json!({"kind": kind, "id": id}))
}

pub fn build_rule_body(
    form: &MultiValueForm,
    now: OffsetDateTime,
) -> Result<serde_json::Value, String> {
    let subject = form
        .clean("subject")
        .ok_or_else(|| "Subject is required".to_owned())?;
    let scope = form.clean("scope").unwrap_or_else(|| "global".to_owned());
    let effect = form.clean("effect").unwrap_or_else(|| "cap".to_owned());
    let mut body = serde_json::Map::new();
    body.insert(
        "subject".into(),
        parse_target(&subject, "everyone", &["user", "guild", "channel"])?,
    );
    body.insert(
        "scope".into(),
        parse_target(&scope, "global", &["guild", "channel"])?,
    );
    body.insert("effect".into(), effect.clone().into());
    let fields = build_fields(form)?;
    if fields.as_object().is_none_or(serde_json::Map::is_empty) {
        return Err("Set at least one limit".to_owned());
    }
    body.insert("fields".into(), fields);
    if effect == "cap" {
        if let Some(cap_class) = form.clean("cap_class") {
            body.insert("cap_class".into(), cap_class.into());
        }
    } else {
        let exempt: Vec<String> = form
            .list_values_any(&["exempt_caps[]", "exempt_caps"])
            .into_iter()
            .filter(|value| EXEMPT_CAPS.contains(&value.as_str()))
            .collect();
        if !exempt.is_empty() {
            body.insert("exempt_caps".into(), exempt.into());
        }
        let bypass: Vec<String> = form
            .list_values_any(&["bypass_community[]", "bypass_community"])
            .into_iter()
            .filter(|value| AUDIO_FIELDS.contains(&value.as_str()))
            .collect();
        if !bypass.is_empty() {
            body.insert("bypass_community".into(), bypass.into());
        }
    }
    if let Some(mode) = form.clean("mode") {
        body.insert("mode".into(), mode.into());
    }
    if let Some(reason) = form.clean("public_reason") {
        body.insert("public_reason".into(), reason.into());
    }
    if let Some(note) = form.clean("note") {
        body.insert("note".into(), note.into());
    }
    if let Some(expires_at) = expiry_from_form(form, now) {
        body.insert("expires_at".into(), expires_at.into());
    }
    Ok(serde_json::Value::Object(body))
}

pub fn build_update_body(
    form: &MultiValueForm,
    now: OffsetDateTime,
) -> Result<serde_json::Value, String> {
    let version = form
        .clean("version")
        .and_then(|value| value.parse::<i64>().ok())
        .filter(|version| *version > 0)
        .ok_or_else(|| "Version is required".to_owned())?;
    let mut body = build_rule_body(form, now)?;
    let object = body
        .as_object_mut()
        .ok_or_else(|| "Invalid rule".to_owned())?;
    object.insert("version".into(), version.into());
    if !object.contains_key("expires_at") && form.bool_value("clear_expiry") {
        object.insert("expires_at".into(), serde_json::Value::Null);
    }
    if !object.contains_key("note") {
        object.insert("note".into(), serde_json::Value::Null);
    }
    for key in ["cap_class", "exempt_caps", "bypass_community"] {
        object.entry(key).or_insert(serde_json::Value::Null);
    }
    Ok(body)
}

pub fn build_profile_body(form: &MultiValueForm) -> Result<serde_json::Value, String> {
    let raw = form
        .first("profile_json")
        .map(str::trim)
        .filter(|raw| !raw.is_empty())
        .ok_or_else(|| "The profile is required".to_owned())?;
    let profile: serde_json::Value = serde_json::from_str(raw)
        .map_err(|error| format!("The profile isn't valid JSON: {error}"))?;
    if !profile.is_object() {
        return Err("The profile must be a JSON object".to_owned());
    }
    Ok(profile)
}

fn optional_number(
    form: &MultiValueForm,
    key: &str,
    scale: i64,
) -> Result<Option<serde_json::Value>, String> {
    if !form.contains_key(key) {
        return Ok(None);
    }
    match form.clean(key) {
        None => Ok(Some(serde_json::Value::Null)),
        Some(raw) => raw
            .parse::<i64>()
            .ok()
            .filter(|value| *value >= 0)
            .map(|value| Some(value.saturating_mul(scale).into()))
            .ok_or_else(|| format!("{key} must be a whole number")),
    }
}

pub struct NodeSetting {
    pub key: &'static str,
    pub label: &'static str,
    pub min: i64,
    pub max: i64,
}

pub const NODE_THRESHOLDS: &[NodeSetting] = &[
    NodeSetting {
        key: "pace_permille",
        label: "Pace from (per mille of the limit)",
        min: 1_050,
        max: 3_000,
    },
    NodeSetting {
        key: "police_permille",
        label: "Police from (per mille of the limit)",
        min: 1_050,
        max: 5_000,
    },
    NodeSetting {
        key: "gross_permille",
        label: "Close at once from (per mille of the limit)",
        min: 1_500,
        max: 10_000,
    },
    NodeSetting {
        key: "grace_camera_ms",
        label: "Camera grace (ms)",
        min: 500,
        max: 30_000,
    },
    NodeSetting {
        key: "grace_screen_ms",
        label: "Web screen share grace (ms)",
        min: 500,
        max: 30_000,
    },
    NodeSetting {
        key: "grace_native_screen_ms",
        label: "Desktop screen share grace (ms)",
        min: 500,
        max: 30_000,
    },
    NodeSetting {
        key: "revoke_cooldown_ms",
        label: "First wait after a revoke (ms)",
        min: 1_000,
        max: 600_000,
    },
];

pub const NODE_RESERVES: &[NodeSetting] = &[
    NodeSetting {
        key: "ingress_percent",
        label: "Ingress reserve (%)",
        min: 0,
        max: 100,
    },
    NodeSetting {
        key: "session_percent",
        label: "Session reserve (%)",
        min: 0,
        max: 100,
    },
];

fn node_group(
    form: &MultiValueForm,
    clear_key: &str,
    settings: &[NodeSetting],
) -> Result<Option<serde_json::Value>, String> {
    if form.bool_value(clear_key) {
        return Ok(Some(serde_json::Value::Null));
    }
    let mut group = serde_json::Map::new();
    for setting in settings {
        if let Some(raw) = form.clean(setting.key) {
            let value = raw
                .parse::<i64>()
                .ok()
                .filter(|value| (setting.min..=setting.max).contains(value))
                .ok_or_else(|| {
                    format!(
                        "{} must be a whole number from {} to {}",
                        setting.label, setting.min, setting.max
                    )
                })?;
            group.insert(setting.key.into(), value.into());
        }
    }
    Ok((!group.is_empty()).then_some(serde_json::Value::Object(group)))
}

pub fn build_node_body(form: &MultiValueForm) -> Result<serde_json::Value, String> {
    let mut body = serde_json::Map::new();
    if form.contains_key("node_mode") {
        body.insert(
            "mode".into(),
            form.clean("node_mode")
                .map_or(serde_json::Value::Null, serde_json::Value::from),
        );
    }
    if form.contains_key("freeze_field") {
        body.insert("freeze".into(), form.bool_value("freeze").into());
    }
    for (form_key, body_key) in [
        ("egress_budget_kbps", "egress_budget_bps"),
        ("ingress_budget_kbps", "ingress_budget_bps"),
    ] {
        if let Some(value) = optional_number(form, form_key, 1000)? {
            body.insert(body_key.into(), value);
        }
    }
    if let Some(value) = optional_number(form, "attestation_streams_max", 1)? {
        body.insert("attestation_streams_max".into(), value);
    }
    if let Some(value) = optional_number(form, "protected_share_max", 1)? {
        if value.as_i64().is_some_and(|percent| percent > 100) {
            return Err("protected_share_max must be a percentage from 0 to 100".to_owned());
        }
        body.insert("protected_share_max".into(), value);
    }
    if let Some(thresholds) = node_group(form, "clear_thresholds", NODE_THRESHOLDS)? {
        body.insert("thresholds".into(), thresholds);
    }
    if let Some(reserves) = node_group(form, "clear_reserves", NODE_RESERVES)? {
        body.insert("reserves".into(), reserves);
    }
    if body.is_empty() {
        return Err("Change at least one setting".to_owned());
    }
    Ok(serde_json::Value::Object(body))
}

pub fn mode_report_flash(verb: &str, report: &QosModeReport) -> FlashData {
    match report.warning.as_deref() {
        Some("targets_only_on_observe_nodes") => FlashData::info(format!(
            "Rule {verb}. The voice servers it applies to are in {} mode, so it won't act yet.",
            report.effective_mode
        )),
        _ => FlashData::success(format!(
            "Rule {verb}. It applies in {} mode.",
            report.effective_mode
        )),
    }
}

fn reason(form: &MultiValueForm) -> Result<String, String> {
    form.clean("audit_log_reason")
        .ok_or_else(|| "An audit log reason is required".to_owned())
}

fn page_url(base: &str, tab: QosTab, extra: &[(&str, &str)]) -> String {
    let mut url = format!("{base}{QOS_PATH}?tab={}", tab.id());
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

async fn voice_qos_page(
    State(state): State<AppState>,
    auth: axum::Extension<AuthContext>,
    Query(query): Query<VoiceQosQuery>,
    request: Request,
) -> Response {
    let csrf_token = csrf::get_csrf_token(&request);
    render_page(&state, &auth.0, &query, &csrf_token, None, None).await
}

async fn render_page(
    state: &AppState,
    auth: &AuthContext,
    query: &VoiceQosQuery,
    csrf_token: &str,
    preview: Option<Result<QosPreview, String>>,
    prefill_override: Option<RuleFormPrefill>,
) -> Response {
    let config = state.config();
    let acls = auth.acls();
    let Some(tab) = effective_tab(query.tab.as_deref(), acls) else {
        return Html(page::no_access_page(config, auth).into_string()).into_response();
    };
    let client = AdminApiClient::new(state.http_client(), config, &auth.session);
    let mut params = VoiceQosPageParams::new(tab, csrf_token, query);
    params.prefill = prefill_override.unwrap_or_else(|| rule_prefill(query));
    params.preview = preview;
    match tab {
        QosTab::Rules => {
            let filters = [
                ("subject", non_empty(query.subject.as_ref())),
                ("scope", non_empty(query.scope.as_ref())),
                ("effect", non_empty(query.effect.as_ref())),
                ("active", non_empty(query.active.as_ref())),
                ("cursor", non_empty(query.cursor.as_ref())),
            ];
            let rules = client.list_voice_qos_rules(&filters).await;
            params.error = error_text(&rules);
            params.rules = rules.ok();
            if let Some(rule_id) = query.rule_id.as_deref().filter(|id| !id.is_empty()) {
                match client.get_voice_qos_rule(rule_id).await {
                    Ok(envelope) => params.editing = Some(envelope.rule),
                    Err(error) => params.error = Some(error.to_string()),
                }
            }
            if acl::has_permission(acls, acl::VOICE_QOS_NODE_LIST) {
                params.nodes = client.list_voice_qos_nodes().await.ok();
            }
        }
        QosTab::Explain => {
            let user_id = non_empty(query.user_id.as_ref());
            let channel_id = non_empty(query.channel_id.as_ref());
            if !user_id.is_empty() && !channel_id.is_empty() {
                let resolved = client
                    .resolve_voice_qos(&[
                        ("user_id", user_id),
                        ("guild_id", non_empty(query.guild_id.as_ref())),
                        ("channel_id", channel_id),
                    ])
                    .await;
                params.error = error_text(&resolved);
                params.resolution = resolved.ok();
            }
        }
        QosTab::Profile => {
            let profile = client.get_voice_qos_profile().await;
            params.error = error_text(&profile);
            params.profile = profile.ok();
        }
        QosTab::Live => {
            let room = non_empty(query.room.as_ref());
            let user_id = non_empty(query.user_id.as_ref());
            if !room.is_empty() {
                let sessions = client.get_voice_qos_live_room(&room).await;
                params.error = error_text(&sessions);
                params.live = sessions.ok().map(|sessions| LiveView::Sessions {
                    title: format!("Room {room}"),
                    sessions,
                });
            } else if !user_id.is_empty() {
                let sessions = client.get_voice_qos_live_user(&user_id).await;
                params.error = error_text(&sessions);
                params.live = sessions.ok().map(|sessions| LiveView::Sessions {
                    title: format!("Sessions of {user_id}"),
                    sessions,
                });
            } else {
                let filters = [
                    ("guild_id", non_empty(query.guild_id.as_ref())),
                    ("channel_id", non_empty(query.channel_id.as_ref())),
                    ("server_id", non_empty(query.server_id.as_ref())),
                    ("tier", non_empty(query.tier.as_ref())),
                    ("min_class", non_empty(query.min_class.as_ref())),
                    ("include_dm", non_empty(query.include_dm.as_ref())),
                    ("cursor", non_empty(query.cursor.as_ref())),
                ];
                let rooms = client.list_voice_qos_live_rooms(&filters).await;
                params.error = error_text(&rooms);
                params.live = rooms.ok().map(LiveView::Rooms);
            }
        }
        QosTab::Premium => {
            let streams = client.list_voice_qos_premium_streams().await;
            params.error = error_text(&streams);
            params.premium = streams.ok();
        }
        QosTab::Events => {
            let filters = [
                ("user_id", non_empty(query.user_id.as_ref())),
                ("guild_id", non_empty(query.guild_id.as_ref())),
                ("channel_id", non_empty(query.channel_id.as_ref())),
                ("since", non_empty(query.since.as_ref())),
            ];
            if filters[..3].iter().any(|(_, value)| !value.is_empty()) {
                let events = client.list_voice_qos_events(&filters).await;
                params.error = error_text(&events);
                params.events = events.ok();
            }
        }
        QosTab::Nodes => {
            let nodes = client.list_voice_qos_nodes().await;
            params.error = error_text(&nodes);
            params.nodes = nodes.ok();
            params.summary = client.get_voice_qos_summary().await.ok();
        }
    }
    Html(page::voice_qos_page(config, auth, &params).into_string()).into_response()
}

async fn voice_qos_post(
    State(state): State<AppState>,
    auth: axum::Extension<AuthContext>,
    Query(action_query): Query<ActionQuery>,
    request: Request,
) -> Response {
    let config = state.config();
    let base = config.base_path.clone();
    let csrf_token = csrf::get_csrf_token(&request);
    let Some(form) = MultiValueForm::from_request(request).await else {
        return Redirect::to(&format!("{base}{QOS_PATH}")).into_response();
    };
    let client = AdminApiClient::new(state.http_client(), config, &auth.0.session);
    let now = OffsetDateTime::now_utc();
    let action = action_query.action.as_deref().unwrap_or("");
    let secure = config.secure_cookies();

    if action == "preview_rule" {
        let preview = match build_rule_body(&form, now) {
            Ok(rule) => {
                let mut body = serde_json::json!({"rule": rule});
                if let Some(rule_id) = form.clean("rule_id") {
                    body["replaces_rule_id"] = rule_id.into();
                }
                client
                    .preview_voice_qos_rule(&body)
                    .await
                    .map_err(|error| error.to_string())
            }
            Err(error) => Err(error),
        };
        let query = VoiceQosQuery {
            tab: Some("rules".to_owned()),
            rule_id: form.clean("rule_id"),
            ..VoiceQosQuery::default()
        };
        let prefill = RuleFormPrefill::from_form(&form);
        return render_page(
            &state,
            &auth.0,
            &query,
            &csrf_token,
            Some(preview),
            Some(prefill),
        )
        .await;
    }

    let (target, outcome) = match action {
        "create_rule" => {
            let outcome = match (reason(&form), build_rule_body(&form, now)) {
                (Ok(reason), Ok(body)) => client
                    .create_voice_qos_rule(&body, &reason)
                    .await
                    .map(|saved| mode_report_flash("created", &saved.mode_report))
                    .unwrap_or_else(|error| {
                        FlashData::error(format!("Couldn't create the rule: {error}"))
                    }),
                (Err(error), _) | (_, Err(error)) => FlashData::error(error),
            };
            (page_url(&base, QosTab::Rules, &[]), outcome)
        }
        "update_rule" => {
            let rule_id = form.clean("rule_id").unwrap_or_default();
            let outcome = match (reason(&form), build_update_body(&form, now)) {
                (Ok(reason), Ok(body)) => client
                    .update_voice_qos_rule(&rule_id, &body, &reason)
                    .await
                    .map(|saved| mode_report_flash("saved", &saved.mode_report))
                    .unwrap_or_else(|error| {
                        FlashData::error(format!("Couldn't save the rule: {error}"))
                    }),
                (Err(error), _) | (_, Err(error)) => FlashData::error(error),
            };
            (
                page_url(&base, QosTab::Rules, &[("rule_id", &rule_id)]),
                outcome,
            )
        }
        "delete_rule" => {
            let rule_id = form.clean("rule_id").unwrap_or_default();
            let version = form
                .clean("version")
                .and_then(|value| value.parse::<i64>().ok())
                .unwrap_or(0);
            let outcome = match reason(&form) {
                Ok(reason) => client
                    .delete_voice_qos_rule(&rule_id, version, &reason)
                    .await
                    .map(|_| FlashData::success("Rule deleted"))
                    .unwrap_or_else(|error| {
                        FlashData::error(format!("Couldn't delete the rule: {error}"))
                    }),
                Err(error) => FlashData::error(error),
            };
            (page_url(&base, QosTab::Rules, &[]), outcome)
        }
        "update_profile" => {
            let outcome = match (reason(&form), build_profile_body(&form)) {
                (Ok(reason), Ok(body)) => client
                    .put_voice_qos_profile(&body, &reason)
                    .await
                    .map(|_| FlashData::success("Profile saved"))
                    .unwrap_or_else(|error| {
                        FlashData::error(format!("Couldn't save the profile: {error}"))
                    }),
                (Err(error), _) | (_, Err(error)) => FlashData::error(error),
            };
            (page_url(&base, QosTab::Profile, &[]), outcome)
        }
        "live_action" => {
            let user_id = form.clean("user_id").unwrap_or_default();
            let mut body =
                serde_json::json!({"action": form.clean("live_action").unwrap_or_default()});
            if let Some(room) = form.clean("room") {
                body["room"] = room.into();
            }
            let outcome = match reason(&form) {
                Ok(reason) => client
                    .act_on_voice_qos_live_user(&user_id, &body, &reason)
                    .await
                    .map(|results| {
                        let done = results.results.iter().filter(|r| r.status == "ok").count();
                        let hidden = match results.hidden_dm_rooms {
                            0 => String::new(),
                            1 => ". 1 direct message call was left alone".to_owned(),
                            count => format!(". {count} direct message calls were left alone"),
                        };
                        FlashData::success(format!(
                            "Done on {done} of {} rooms{hidden}",
                            results.results.len()
                        ))
                    })
                    .unwrap_or_else(|error| FlashData::error(format!("Couldn't do that: {error}"))),
                Err(error) => FlashData::error(error),
            };
            (
                page_url(&base, QosTab::Live, &[("user_id", &user_id)]),
                outcome,
            )
        }
        "update_node" => {
            let server_id = form.clean("server_id").unwrap_or_default();
            let outcome = match (reason(&form), build_node_body(&form)) {
                (Ok(reason), Ok(body)) => client
                    .update_voice_qos_node(&server_id, &body, &reason)
                    .await
                    .map(|_| FlashData::success(format!("Policy of {server_id} saved")))
                    .unwrap_or_else(|error| {
                        FlashData::error(format!("Couldn't save the policy: {error}"))
                    }),
                (Err(error), _) | (_, Err(error)) => FlashData::error(error),
            };
            (page_url(&base, QosTab::Nodes, &[]), outcome)
        }
        "reconcile" => {
            let scope = form.clean("scope").unwrap_or_else(|| "all".to_owned());
            let outcome = match reason(&form) {
                Ok(reason) => client
                    .reconcile_voice_qos(&scope, &reason)
                    .await
                    .map(|_| FlashData::success(format!("Reconcile of {scope} queued")))
                    .unwrap_or_else(|error| {
                        FlashData::error(format!("Couldn't reconcile: {error}"))
                    }),
                Err(error) => FlashData::error(error),
            };
            (page_url(&base, QosTab::Nodes, &[]), outcome)
        }
        _ => (
            page_url(&base, QosTab::Rules, &[]),
            FlashData::error("Unknown action"),
        ),
    };
    flash::redirect_with_flash(&target, outcome, secure)
}
