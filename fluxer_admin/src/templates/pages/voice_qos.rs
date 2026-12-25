// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::{
    acl,
    api::types::{
        QosEvents, QosNode, QosNodeStatus, QosNodes, QosPremiumStreams, QosPreview,
        QosProfileEnvelope, QosResolution, QosRoom, QosRooms, QosRule, QosRuleList, QosSession,
        QosSessions, QosSummary,
    },
    config::AdminConfig,
    middleware::auth::AuthContext,
    routes::voice_qos::{
        AUDIO_FIELDS, EXPIRY_CHOICES, NODE_RESERVES, NODE_THRESHOLDS, NUMERIC_FIELDS, QOS_PATH,
        SOURCES, VoiceQosQuery, form_field_name, is_bitrate_field,
    },
    templates::{
        components::{
            auto_refresh::auto_refresh,
            error_display::error_alert,
            form::{
                FORM_INPUT_CLASS, FORM_SELECT_CLASS, FORM_TEXTAREA_CLASS, csrf_input,
                danger_button, secondary_button, secondary_button_link, submit_button,
            },
            page_container::{card_with_header, page_header},
        },
        layout::admin_layout,
    },
    utils::forms::MultiValueForm,
};
use maud::{Markup, html};

const NODES_REFRESH_MS: u32 = 10_000;
const LABEL_CLASS: &str = "text-sm font-medium text-neutral-700";
const TH_CLASS: &str = "whitespace-nowrap px-3 py-2 text-left text-xs font-medium text-neutral-600";
const TD_CLASS: &str = "px-3 py-2 align-top text-sm text-neutral-900";
const LINK_CLASS: &str = "text-blue-600 hover:underline";
const MODES: &[(&str, &str)] = &[
    ("off", "Off"),
    ("observe", "Observe"),
    ("hint", "Hint"),
    ("enforce", "Enforce"),
];

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum QosTab {
    Rules,
    Explain,
    Profile,
    Live,
    Premium,
    Events,
    Nodes,
}

impl QosTab {
    pub const ALL: [QosTab; 7] = [
        QosTab::Rules,
        QosTab::Explain,
        QosTab::Profile,
        QosTab::Live,
        QosTab::Premium,
        QosTab::Events,
        QosTab::Nodes,
    ];

    pub fn parse(raw: &str) -> Option<Self> {
        Self::ALL.iter().copied().find(|tab| tab.id() == raw)
    }

    pub fn id(self) -> &'static str {
        match self {
            QosTab::Rules => "rules",
            QosTab::Explain => "explain",
            QosTab::Profile => "profile",
            QosTab::Live => "live",
            QosTab::Premium => "premium",
            QosTab::Events => "events",
            QosTab::Nodes => "nodes",
        }
    }

    pub fn label(self) -> &'static str {
        match self {
            QosTab::Rules => "Rules",
            QosTab::Explain => "Explain",
            QosTab::Profile => "Profile",
            QosTab::Live => "Live",
            QosTab::Premium => "Premium streams",
            QosTab::Events => "Events",
            QosTab::Nodes => "Nodes",
        }
    }
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct RuleFormPrefill {
    pub subject: String,
    pub scope: String,
    pub effect: String,
    pub expires_in: String,
    pub deny: Vec<String>,
    pub public_reason: String,
    pub fields: Vec<(String, String)>,
}

impl RuleFormPrefill {
    pub fn from_form(form: &MultiValueForm) -> Self {
        Self {
            subject: form.clean("subject").unwrap_or_default(),
            scope: form.clean("scope").unwrap_or_default(),
            effect: form.clean("effect").unwrap_or_else(|| "cap".to_owned()),
            expires_in: form.clean("expires_in").unwrap_or_default(),
            deny: form.list_values_any(&["deny[]", "deny"]),
            public_reason: form
                .clean("public_reason")
                .unwrap_or_else(|| "staff".to_owned()),
            fields: NUMERIC_FIELDS
                .iter()
                .filter_map(|field| {
                    form.clean(&form_field_name(field))
                        .map(|value| ((*field).to_owned(), value))
                })
                .chain(form.clean("class").map(|value| ("class".to_owned(), value)))
                .collect(),
        }
    }

    fn field(&self, name: &str) -> &str {
        self.fields
            .iter()
            .find(|(field, _)| field == name)
            .map_or("", |(_, value)| value.as_str())
    }
}

pub enum LiveView {
    Rooms(QosRooms),
    Sessions {
        title: String,
        sessions: QosSessions,
    },
}

pub struct VoiceQosPageParams<'a> {
    pub tab: QosTab,
    pub csrf_token: &'a str,
    pub query: &'a VoiceQosQuery,
    pub error: Option<String>,
    pub rules: Option<QosRuleList>,
    pub editing: Option<QosRule>,
    pub prefill: RuleFormPrefill,
    pub preview: Option<Result<QosPreview, String>>,
    pub resolution: Option<QosResolution>,
    pub profile: Option<QosProfileEnvelope>,
    pub live: Option<LiveView>,
    pub premium: Option<QosPremiumStreams>,
    pub events: Option<QosEvents>,
    pub nodes: Option<QosNodes>,
    pub summary: Option<QosSummary>,
}

impl<'a> VoiceQosPageParams<'a> {
    pub fn new(tab: QosTab, csrf_token: &'a str, query: &'a VoiceQosQuery) -> Self {
        Self {
            tab,
            csrf_token,
            query,
            error: None,
            rules: None,
            editing: None,
            prefill: RuleFormPrefill::default(),
            preview: None,
            resolution: None,
            profile: None,
            live: None,
            premium: None,
            events: None,
            nodes: None,
            summary: None,
        }
    }
}

fn q(value: Option<&String>) -> &str {
    value.map_or("", String::as_str)
}

fn url(base: &str, pairs: &[(&str, &str)]) -> String {
    let mut out = format!("{base}{QOS_PATH}");
    let mut first = true;
    for (key, value) in pairs.iter().filter(|(_, value)| !value.is_empty()) {
        out.push(if first { '?' } else { '&' });
        first = false;
        out.push_str(key);
        out.push('=');
        out.push_str(&urlencoding::encode(value));
    }
    out
}

#[derive(Clone, Copy, Debug)]
pub enum QosLinkTarget<'a> {
    User(&'a str),
    Guild(&'a str),
    Channel(&'a str),
}

pub fn voice_quality_links(
    config: &AdminConfig,
    acls: &[String],
    target: QosLinkTarget<'_>,
) -> Markup {
    let base = &config.base_path;
    let (rules_key, rules_value, id_key, id) = match target {
        QosLinkTarget::User(id) => ("subject", format!("user:{id}"), "user_id", id),
        QosLinkTarget::Guild(id) => ("scope", format!("guild:{id}"), "guild_id", id),
        QosLinkTarget::Channel(id) => ("scope", format!("channel:{id}"), "channel_id", id),
    };
    let can_rules = acl::has_permission(acls, acl::VOICE_QOS_RULE_LIST);
    let can_live = acl::has_permission(acls, acl::VOICE_QOS_LIVE_LIST);
    html! {
        @if can_rules || can_live {
            p class="text-sm text-neutral-600" data-voice-quality-links="" {
                "Voice quality: "
                @if can_live {
                    a class=(LINK_CLASS) href=(url(base, &[("tab", "live"), (id_key, id)])) { "live" }
                    ", "
                    a class=(LINK_CLASS) href=(url(base, &[("tab", "events"), (id_key, id)])) { "events" }
                }
                @if can_rules {
                    @if can_live { ", " }
                    a class=(LINK_CLASS) href=(url(base, &[("tab", "rules"), (rules_key, &rules_value)])) { "rules" }
                }
            }
        }
    }
}

fn opt_num(value: Option<i64>) -> String {
    value.map_or_else(|| "-".to_owned(), |value| value.to_string())
}

fn kbps(value: Option<i64>) -> String {
    value.map_or_else(|| "-".to_owned(), |bps| format!("{} kbit/s", bps / 1000))
}

fn json_value(value: &serde_json::Value) -> String {
    match value {
        serde_json::Value::Null => "-".to_owned(),
        serde_json::Value::String(text) => text.clone(),
        serde_json::Value::Array(items) => {
            items.iter().map(json_value).collect::<Vec<_>>().join(", ")
        }
        other => other.to_string(),
    }
}

pub fn field_label(field: &str) -> String {
    let label = match field {
        "class" => "Priority class",
        "screen_max_bitrate_bps" => "Screen bitrate",
        "screen_max_framerate" => "Screen frame rate",
        "screen_max_pixels" => "Screen pixels",
        "screen_max_long_edge" => "Screen long edge",
        "screen_max_layers" => "Screen layers",
        "camera_max_bitrate_bps" => "Camera bitrate",
        "camera_max_framerate" => "Camera frame rate",
        "camera_max_pixels" => "Camera pixels",
        "camera_max_long_edge" => "Camera long edge",
        "camera_max_layers" => "Camera layers",
        "mic_max_bitrate_bps" => "Microphone bitrate",
        "screen_audio_max_bitrate_bps" => "Screen audio bitrate",
        "egress_max_bps" => "Download allowance",
        "room_video_ceiling_bps" => "Room video ceiling per viewer",
        "room_egress_budget_bps" => "Room egress budget",
        "room_ingress_budget_bps" => "Room ingress budget",
        "resolution_trust" => "Resolution trust",
        "deny" => "Not allowed",
        "mode" => "Mode",
        other => other,
    };
    if is_bitrate_field(field) {
        format!("{label} (kbit/s)")
    } else {
        label.to_owned()
    }
}

pub fn level_label(level: &str) -> &'static str {
    match level {
        "inform" => "Told the limit",
        "pace" => "Pacing",
        "shed" => "Top layer shed",
        "thin" => "Thinning",
        "police" => "Policing",
        "pause" => "Paused",
        "revoke" => "Revoked",
        "disconnect" => "Disconnected",
        _ => "Unknown step",
    }
}

pub fn denied_sources(deny: i64) -> String {
    let names: Vec<&str> = ["screen", "camera", "mic", "screen_audio"]
        .iter()
        .enumerate()
        .filter(|(bit, _)| deny & (1 << bit) != 0)
        .map(|(_, source)| source_label(source))
        .collect();
    if names.is_empty() {
        "none".to_owned()
    } else {
        names.join(", ")
    }
}

fn pixels(value: Option<i64>) -> String {
    value.map_or_else(|| "-".to_owned(), |count| format!("{count} px"))
}

pub fn source_label(source: &str) -> &'static str {
    match source {
        "screen" => "Screen share",
        "camera" => "Camera",
        "mic" => "Microphone",
        "screen_audio" => "Screen share audio",
        _ => "Unknown source",
    }
}

fn fields_summary(fields: &serde_json::Map<String, serde_json::Value>) -> Markup {
    html! {
        ul class="space-y-0.5" {
            @for (key, value) in fields {
                li {
                    span class="text-neutral-500" { (field_label(key)) ": " }
                    @if is_bitrate_field(key) {
                        (kbps(value.as_i64()).trim_end_matches(" kbit/s"))
                    } @else {
                        (json_value(value))
                    }
                }
            }
        }
    }
}

fn text_field(name: &str, label: &str, value: &str, placeholder: &str) -> Markup {
    html! {
        div class="flex flex-col gap-1" {
            label for=(name) class=(LABEL_CLASS) { (label) }
            input type="text" id=(name) name=(name) value=(value) placeholder=(placeholder)
                class=(FORM_INPUT_CLASS);
        }
    }
}

fn select_field(name: &str, label: &str, options: &[(&str, &str)], selected: &str) -> Markup {
    html! {
        div class="flex flex-col gap-1" {
            label for=(name) class=(LABEL_CLASS) { (label) }
            select id=(name) name=(name) class=(FORM_SELECT_CLASS) {
                @for (value, text) in options {
                    option value=(value) selected[*value == selected] { (text) }
                }
            }
        }
    }
}

fn checkbox(name: &str, value: &str, label: &str, checked: bool) -> Markup {
    html! {
        label class="inline-flex items-center gap-2 text-sm text-neutral-700" {
            input type="checkbox" name=(name) value=(value) checked[checked];
            (label)
        }
    }
}

fn reason_field(id: &str) -> Markup {
    html! {
        div class="flex flex-col gap-1" {
            label for=(id) class=(LABEL_CLASS) { "Audit log reason" }
            input type="text" id=(id) name="audit_log_reason" required maxlength="512"
                class=(FORM_INPUT_CLASS);
        }
    }
}

fn node_statuses(nodes: &[QosNodeStatus]) -> Markup {
    let missing: Vec<&QosNodeStatus> = nodes.iter().filter(|node| node.status != "ok").collect();
    html! {
        @if !missing.is_empty() {
            div class="rounded-lg border border-amber-200 bg-amber-50 px-4 py-3 text-sm text-amber-900" role="status" {
                "Some voice servers didn't answer, so this list may be incomplete: "
                @for (index, node) in missing.iter().enumerate() {
                    @if index > 0 { ", " }
                    (node.server_id) " (" (node.status) ")"
                }
            }
        }
    }
}

fn refresh_link(href: &str) -> Markup {
    secondary_button_link("Refresh", href)
}

fn tab_nav(config: &AdminConfig, active: QosTab, acls: &[String]) -> Markup {
    html! {
        nav aria-label="Voice quality sections" class="table-scroll mb-6 flex gap-1 overflow-x-auto border-b border-neutral-200" {
            @for tab in QosTab::ALL {
                @if crate::routes::voice_qos::tab_visible(tab, acls) {
                    @let class = if tab == active {
                        "border-b-2 border-neutral-900 px-3 py-2 text-sm font-medium text-neutral-900"
                    } else {
                        "border-b-2 border-transparent px-3 py-2 text-sm font-medium text-neutral-500 hover:text-neutral-800"
                    };
                    a href=(url(&config.base_path, &[("tab", tab.id())]))
                        aria-current=[(tab == active).then_some("page")] class=(class) {
                        (tab.label())
                    }
                }
            }
        }
    }
}

pub fn no_access_page(config: &AdminConfig, auth: &AuthContext) -> Markup {
    let content = html! {
        (page_header("Voice quality", None))
        (error_alert("You don't have access to any voice quality view."))
    };
    admin_layout(
        config,
        auth,
        "Voice quality",
        "voice-quality",
        None,
        content,
    )
}

pub fn voice_qos_page(
    config: &AdminConfig,
    auth: &AuthContext,
    params: &VoiceQosPageParams<'_>,
) -> Markup {
    let acls = auth.acls();
    let content = html! {
        (page_header(
            "Voice quality",
            Some("Limits, priority and live quality of calls on the Fluxer voice server"),
        ))
        (tab_nav(config, params.tab, acls))
        @if let Some(error) = &params.error {
            div class="mb-4" { (error_alert(error)) }
        }
        div class="space-y-6" {
            @match params.tab {
                QosTab::Rules => (rules_tab(config, acls, params)),
                QosTab::Explain => (explain_tab(config, params)),
                QosTab::Profile => (profile_tab(config, acls, params)),
                QosTab::Live => (live_tab(config, acls, params)),
                QosTab::Premium => (premium_tab(config, params)),
                QosTab::Events => (events_tab(config, params)),
                QosTab::Nodes => (nodes_tab(config, acls, params)),
            }
        }
        (auto_refresh(params.tab == QosTab::Nodes, NODES_REFRESH_MS))
    };
    admin_layout(
        config,
        auth,
        "Voice quality",
        "voice-quality",
        None,
        content,
    )
}

pub fn fleet_mode(nodes: &QosNodes) -> Option<&str> {
    let rank = |mode: &str| MODES.iter().position(|(id, _)| *id == mode);
    nodes
        .nodes
        .iter()
        .filter(|node| node.capabilities.iter().any(|c| c == "qos.v1"))
        .filter_map(|node| node.mode.as_deref())
        .max_by_key(|mode| rank(mode))
}

pub fn rule_acts_as(rule: &QosRule, fleet: Option<&str>) -> String {
    if rule.mode == "observe" {
        return "observe".to_owned();
    }
    fleet.unwrap_or("unknown").to_owned()
}

fn rules_tab(config: &AdminConfig, acls: &[String], params: &VoiceQosPageParams<'_>) -> Markup {
    let base = &config.base_path;
    let query = params.query;
    let fleet = params.nodes.as_ref().and_then(fleet_mode);
    let can_create = acl::has_permission(acls, acl::VOICE_QOS_RULE_CREATE);
    html! {
        @if let Some(mode) = fleet.filter(|mode| matches!(*mode, "off" | "observe")) {
            div class="rounded-lg border border-amber-200 bg-amber-50 px-4 py-3 text-sm text-amber-900" role="status" {
                "The highest mode on any voice server is " (mode) ", so enforcing rules won't act yet."
            }
        }
        form method="get" action={(base) (QOS_PATH)} class="grid grid-cols-1 gap-3 sm:grid-cols-5 sm:items-end" {
            input type="hidden" name="tab" value="rules";
            (text_field("subject", "Subject", q(query.subject.as_ref()), "user:123 or everyone"))
            (text_field("scope", "Scope", q(query.scope.as_ref()), "global, guild:123 or channel:123"))
            (select_field("effect", "Effect", &[("", "Any"), ("raise", "Raise"), ("cap", "Cap")], q(query.effect.as_ref())))
            (select_field("active", "Status", &[("", "Any"), ("true", "Active"), ("false", "Expired")], q(query.active.as_ref())))
            div { (submit_button("Filter")) }
        }
        @if let Some(list) = &params.rules {
            @if list.hidden_dm_rules > 0 {
                p class="text-sm text-neutral-500" { (list.hidden_dm_rules) " rules on direct message calls are hidden from you." }
            }
            (rules_table(config, &list.rules, fleet))
            @if let Some(cursor) = &list.next_cursor {
                a class=(LINK_CLASS) href=(url(base, &[
                    ("tab", "rules"),
                    ("subject", q(query.subject.as_ref())),
                    ("scope", q(query.scope.as_ref())),
                    ("effect", q(query.effect.as_ref())),
                    ("active", q(query.active.as_ref())),
                    ("cursor", cursor),
                ])) { "Next page" }
            }
        }
        @if let Some(preview) = &params.preview {
            (preview_card(preview))
        }
        @if let Some(rule) = &params.editing {
            (edit_rule_card(config, acls, params, rule))
        } @else if can_create {
            (card_with_header("New rule", rule_form(config, params.csrf_token, &params.prefill, None)))
        }
    }
}

fn rules_table(config: &AdminConfig, rules: &[QosRule], fleet: Option<&str>) -> Markup {
    if rules.is_empty() {
        return html! { p class="text-sm text-neutral-500" { "No rules match." } };
    }
    html! {
        div class="table-scroll overflow-x-auto rounded-lg border border-neutral-200 bg-white" {
            table class="min-w-full divide-y divide-neutral-200" {
                thead class="bg-neutral-50" {
                    tr {
                        @for header in ["Rule", "Subject", "Scope", "Effect", "Limits", "Acts as", "Expires", "Note", "Version"] {
                            th class=(TH_CLASS) { (header) }
                        }
                    }
                }
                tbody class="divide-y divide-neutral-200" {
                    @for rule in rules {
                        tr {
                            td class=(TD_CLASS) {
                                a class=(LINK_CLASS) href=(url(&config.base_path, &[("tab", "rules"), ("rule_id", &rule.rule_id)])) {
                                    (rule.rule_id)
                                }
                            }
                            td class=(TD_CLASS) { (rule.subject.label()) }
                            td class=(TD_CLASS) { (rule.scope.label()) }
                            td class=(TD_CLASS) {
                                (rule.effect)
                                @if let Some(cap_class) = &rule.cap_class { " (" (cap_class) ")" }
                            }
                            td class=(TD_CLASS) { (fields_summary(&rule.fields)) }
                            td class=(TD_CLASS) { (rule_acts_as(rule, fleet)) }
                            td class=(TD_CLASS) {
                                @if !rule.active { "Expired " }
                                (rule.expires_at.as_deref().unwrap_or("Never"))
                            }
                            td class=(TD_CLASS) { (rule.note.as_deref().unwrap_or("")) }
                            td class=(TD_CLASS) { (rule.version) }
                        }
                    }
                }
            }
        }
    }
}

fn preview_card(preview: &Result<QosPreview, String>) -> Markup {
    card_with_header(
        "Preview",
        html! {
            @match preview {
                Err(error) => (error_alert(error)),
                Ok(preview) => {
                    p class="text-sm text-neutral-900" {
                        (preview.affected_sessions) " live sessions of "
                        (preview.affected_users) " people would change. Nothing was saved."
                    }
                    @if preview.mode_report.warning.is_some() {
                        p class="mt-2 text-sm text-amber-900" {
                            "The voice servers this applies to are in " (preview.mode_report.effective_mode)
                            " mode, so the rule won't act yet."
                        }
                    }
                    (node_statuses(&preview.nodes))
                    @if !preview.diffs.is_empty() {
                        ul class="mt-3 space-y-2 text-sm" {
                            @for diff in &preview.diffs {
                                li {
                                    span class="font-medium" { (diff.user_id) }
                                    " in " (diff.room) " on " (diff.server_id) ": "
                                    @for (index, change) in diff.changes.iter().enumerate() {
                                        @if index > 0 { ", " }
                                        (field_label(&change.field)) " " (json_value(&change.before)) " to " (json_value(&change.after))
                                    }
                                }
                            }
                        }
                        @if preview.truncated {
                            p class="mt-2 text-sm text-neutral-500" { "More sessions change than are listed here." }
                        }
                    }
                }
            }
        },
    )
}

fn edit_rule_card(
    config: &AdminConfig,
    acls: &[String],
    params: &VoiceQosPageParams<'_>,
    rule: &QosRule,
) -> Markup {
    let prefill = RuleFormPrefill {
        subject: rule.subject.label(),
        scope: rule.scope.label(),
        effect: rule.effect.clone(),
        expires_in: String::new(),
        deny: rule
            .fields
            .get("deny")
            .and_then(|value| value.as_array())
            .map(|items| {
                items
                    .iter()
                    .filter_map(|item| item.as_str().map(str::to_owned))
                    .collect()
            })
            .unwrap_or_default(),
        public_reason: rule.public_reason.clone(),
        fields: rule
            .fields
            .iter()
            .filter_map(|(key, value)| {
                let number = value.as_i64()?;
                let shown = if is_bitrate_field(key) {
                    number / 1000
                } else {
                    number
                };
                Some((key.clone(), shown.to_string()))
            })
            .collect(),
    };
    let base = &config.base_path;
    html! {
        @if acl::has_permission(acls, acl::VOICE_QOS_RULE_UPDATE) {
            (card_with_header(&format!("Edit rule {}", rule.rule_id), rule_form(config, params.csrf_token, &prefill, Some(rule))))
        }
        @if acl::has_permission(acls, acl::VOICE_QOS_RULE_DELETE) {
            (card_with_header("Delete rule", html! {
                form method="post" action={(base) (QOS_PATH) "?action=delete_rule"} class="space-y-3" {
                    (csrf_input(params.csrf_token))
                    input type="hidden" name="rule_id" value=(rule.rule_id);
                    input type="hidden" name="version" value=(rule.version);
                    (reason_field("delete_reason"))
                    (danger_button("Delete rule"))
                }
            }))
        }
        a class=(LINK_CLASS) href=(url(base, &[("tab", "rules")])) { "Back to every rule" }
    }
}

fn rule_form(
    config: &AdminConfig,
    csrf_token: &str,
    prefill: &RuleFormPrefill,
    editing: Option<&QosRule>,
) -> Markup {
    let base = &config.base_path;
    let action = if editing.is_some() {
        "update_rule"
    } else {
        "create_rule"
    };
    let mut expiry_options: Vec<(&str, &str)> =
        vec![("", if editing.is_some() { "Keep" } else { "Never" })];
    expiry_options.extend(EXPIRY_CHOICES.iter().map(|(key, _)| {
        let label = match *key {
            "10m" => "In 10 minutes",
            "1h" => "In 1 hour",
            "1d" => "In 1 day",
            "7d" => "In 7 days",
            "30d" => "In 30 days",
            _ => "In 365 days",
        };
        (*key, label)
    }));
    html! {
        form method="post" action={(base) (QOS_PATH) "?action=" (action)} class="space-y-4" {
            (csrf_input(csrf_token))
            @if let Some(rule) = editing {
                input type="hidden" name="rule_id" value=(rule.rule_id);
                input type="hidden" name="version" value=(rule.version);
            }
            div class="grid grid-cols-1 gap-3 sm:grid-cols-3" {
                (text_field("subject", "Subject", &prefill.subject, "user:123, guild:123, channel:123 or everyone"))
                (text_field("scope", "Scope", &prefill.scope, "global, guild:123 or channel:123"))
                (select_field("effect", "Effect", &[("cap", "Cap"), ("raise", "Raise")], &prefill.effect))
            }
            div class="grid grid-cols-1 gap-3 sm:grid-cols-4" {
                (text_field("class", "Priority class (0 to 4)", prefill.field("class"), ""))
                @for field in NUMERIC_FIELDS {
                    (text_field(&form_field_name(field), &field_label(field), prefill.field(field), ""))
                }
            }
            p class="text-sm text-neutral-500" {
                "A cap of 0 on a screen, camera or audio field stops that source. Caps below 150 kbit/s video, 8 kbit/s audio, 5 frames per second or 320 by 180 pixels are refused."
            }
            fieldset class="space-y-1" {
                legend class=(LABEL_CLASS) { "Not allowed" }
                div class="flex flex-wrap gap-4" {
                    @for source in SOURCES {
                        (checkbox("deny[]", source, source_label(source), prefill.deny.iter().any(|d| d == source)))
                    }
                }
            }
            div class="grid grid-cols-1 gap-3 sm:grid-cols-3" {
                (select_field("resolution_trust", "Resolution trust", &[("", "Unchanged"), ("declared_ok", "Declared is enough"), ("attested", "Attested"), ("verified_required", "Verified only")], editing.and_then(|r| r.fields.get("resolution_trust")).and_then(|v| v.as_str()).unwrap_or("")))
                (select_field("default_mode", "Mode for matched sessions", &[("", "Unchanged"), ("off", "Off"), ("observe", "Observe"), ("hint", "Hint"), ("enforce", "Enforce")], editing.and_then(|r| r.fields.get("mode")).and_then(|v| v.as_str()).unwrap_or("")))
                (select_field("mode", "Rule mode", &[("enforce", "Enforce"), ("observe", "Observe only")], editing.map_or("enforce", |r| r.mode.as_str())))
            }
            div class="grid grid-cols-1 gap-3 sm:grid-cols-3" {
                (select_field("cap_class", "Cap kind", &[("staff", "Staff"), ("abuse", "Abuse"), ("load", "Load"), ("room", "Room")], editing.and_then(|r| r.cap_class.as_deref()).unwrap_or("staff")))
                (select_field("public_reason", "Reason people see", &[("staff", "Staff"), ("entitlement", "Plan"), ("channel", "Channel"), ("community", "Community"), ("node_busy", "Service busy"), ("over_limit", "Over the limit")], &prefill.public_reason))
                (select_field("expires_in", "Expires", &expiry_options, &prefill.expires_in))
            }
            @if editing.and_then(|r| r.expires_at.as_ref()).is_some() {
                (checkbox("clear_expiry", "true", "Remove the expiry", false))
            }
            fieldset class="space-y-1" {
                legend class=(LABEL_CLASS) { "For raises" }
                div class="flex flex-wrap gap-4" {
                    (checkbox("exempt_caps[]", "load", "Skip load caps", editing.is_some_and(|r| r.exempt_caps.iter().any(|c| c == "load"))))
                    (checkbox("exempt_caps[]", "room", "Skip room caps", editing.is_some_and(|r| r.exempt_caps.iter().any(|c| c == "room"))))
                    @for field in AUDIO_FIELDS {
                        (checkbox("bypass_community[]", field, &format!("{} past the channel bitrate", field_label(field).replace(" (kbit/s)", "")), editing.is_some_and(|r| r.bypass_community.iter().any(|c| c == field))))
                    }
                }
            }
            div class="flex flex-col gap-1" {
                label for="note" class=(LABEL_CLASS) { "Staff note" }
                textarea id="note" name="note" maxlength="512" rows="2" class=(FORM_TEXTAREA_CLASS) {
                    (editing.and_then(|r| r.note.as_deref()).unwrap_or(""))
                }
            }
            (reason_field(if editing.is_some() { "edit_reason" } else { "create_reason" }))
            div class="flex flex-wrap gap-2" {
                button type="submit" formaction={(base) (QOS_PATH) "?action=preview_rule"} formnovalidate
                    class="inline-flex items-center justify-center gap-2 rounded-lg border border-neutral-300 bg-neutral-50 px-4 py-2 font-medium text-base text-neutral-700 hover:border-neutral-400" {
                    "Preview"
                }
                (submit_button(if editing.is_some() { "Save rule" } else { "Create rule" }))
            }
        }
    }
}

fn explain_tab(config: &AdminConfig, params: &VoiceQosPageParams<'_>) -> Markup {
    let query = params.query;
    html! {
        form method="get" action={(config.base_path) (QOS_PATH)} class="grid grid-cols-1 gap-3 sm:grid-cols-4 sm:items-end" {
            input type="hidden" name="tab" value="explain";
            (text_field("user_id", "User ID", q(query.user_id.as_ref()), ""))
            (text_field("guild_id", "Guild ID", q(query.guild_id.as_ref()), "Empty for a direct message call"))
            (text_field("channel_id", "Channel ID", q(query.channel_id.as_ref()), ""))
            div { (submit_button("Explain")) }
        }
        @if let Some(resolution) = &params.resolution {
            (card_with_header("Effective limits", html! {
                p class="mb-3 text-sm text-neutral-700" {
                    "Tier " (resolution.tier) ", default mode " (resolution.mode)
                    @if let Some(until) = &resolution.valid_until { ", changes at " (until) }
                    @if !resolution.labels.is_empty() { ". Labels: " (resolution.labels.join(", ")) }
                }
                div class="table-scroll overflow-x-auto" {
                    table class="min-w-full divide-y divide-neutral-200" {
                        thead { tr { @for header in ["Field", "Value", "Decided by", "Other inputs"] { th class=(TH_CLASS) { (header) } } } }
                        tbody class="divide-y divide-neutral-200" {
                            @for entry in &resolution.trace {
                                tr {
                                    td class=(TD_CLASS) { (field_label(&entry.field)) }
                                    td class=(TD_CLASS) { (json_value(&entry.value)) }
                                    td class=(TD_CLASS) { (entry.winner) }
                                    td class=(TD_CLASS) {
                                        ul {
                                            @for candidate in &entry.candidates {
                                                li class=(if candidate.applied { "font-medium" } else { "text-neutral-500" }) {
                                                    (candidate.input)
                                                    @if let Some(rule_id) = &candidate.rule_id {
                                                        " "
                                                        a class=(LINK_CLASS) href=(url(&config.base_path, &[("tab", "rules"), ("rule_id", rule_id)])) { (rule_id) }
                                                    }
                                                    @if let Some(limit_rule_id) = &candidate.limit_rule_id {
                                                        " limit rule " (limit_rule_id)
                                                    }
                                                    ": " (json_value(&candidate.value))
                                                    @if let Some(note) = &candidate.note { " (" (note) ")" }
                                                }
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            }))
        }
    }
}

fn profile_tab(config: &AdminConfig, acls: &[String], params: &VoiceQosPageParams<'_>) -> Markup {
    let Some(envelope) = &params.profile else {
        return html! {};
    };
    let pretty = serde_json::to_string_pretty(&envelope.profile).unwrap_or_default();
    let can_update = acl::has_permission(acls, acl::VOICE_QOS_PROFILE_UPDATE);
    html! {
        (card_with_header("Instance profile", html! {
            p class="mb-3 text-sm text-neutral-600" {
                "The default mode, priority classes, priority by user trait, reserves, ladder timings, attestation and fallback limits of every session. Fields you leave out take their defaults."
            }
            form method="post" action={(config.base_path) (QOS_PATH) "?action=update_profile"} class="space-y-4" {
                (csrf_input(params.csrf_token))
                div class="flex flex-col gap-1" {
                    label for="profile_json" class=(LABEL_CLASS) { "Profile" }
                    textarea id="profile_json" name="profile_json" rows="24" spellcheck="false"
                        readonly[!can_update]
                        class={(FORM_TEXTAREA_CLASS) " font-mono"} { (pretty) }
                }
                @if can_update {
                    (reason_field("profile_reason"))
                    (submit_button("Save profile"))
                }
            }
        }))
    }
}

fn live_tab(config: &AdminConfig, acls: &[String], params: &VoiceQosPageParams<'_>) -> Markup {
    let query = params.query;
    let base = &config.base_path;
    let can_dm = acl::has_permission(acls, acl::VOICE_QOS_DM_LIST);
    html! {
        form method="get" action={(base) (QOS_PATH)} class="grid grid-cols-1 gap-3 sm:grid-cols-6 sm:items-end" {
            input type="hidden" name="tab" value="live";
            (text_field("guild_id", "Guild ID", q(query.guild_id.as_ref()), ""))
            (text_field("channel_id", "Channel ID", q(query.channel_id.as_ref()), ""))
            (text_field("server_id", "Voice server", q(query.server_id.as_ref()), ""))
            (select_field("tier", "Tier", &[("", "Any"), ("standard", "Standard"), ("premium", "Premium"), ("guild_perk", "Community perk"), ("staff", "Staff")], q(query.tier.as_ref())))
            @if can_dm {
                (select_field("include_dm", "Direct message calls", &[("", "Leave out"), ("true", "Include")], q(query.include_dm.as_ref())))
            }
            div { (submit_button("Show rooms")) }
        }
        form method="get" action={(base) (QOS_PATH)} class="flex flex-wrap items-end gap-3" {
            input type="hidden" name="tab" value="live";
            (text_field("user_id", "Sessions of user ID", q(query.user_id.as_ref()), ""))
            (submit_button("Show sessions"))
        }
        @match &params.live {
            Some(LiveView::Rooms(rooms)) => (rooms_table(config, rooms)),
            Some(LiveView::Sessions { title, sessions }) => {
                div class="flex items-center justify-between gap-3" {
                    h2 class="text-base font-semibold text-neutral-900" { (title) }
                    (refresh_link(&url(base, &[("tab", "live"), ("room", q(query.room.as_ref())), ("user_id", q(query.user_id.as_ref()))])))
                }
                (node_statuses(&sessions.nodes))
                @if sessions.hidden_dm_sessions == 1 {
                    p class="text-sm text-neutral-500" { "1 session in a direct message call is hidden from you." }
                } @else if sessions.hidden_dm_sessions > 1 {
                    p class="text-sm text-neutral-500" { (sessions.hidden_dm_sessions) " sessions in direct message calls are hidden from you." }
                }
                @if sessions.sessions.is_empty() {
                    p class="text-sm text-neutral-500" { "No live sessions." }
                }
                @for session in &sessions.sessions {
                    (session_card(config, acls, params.csrf_token, session))
                }
            }
            None => {}
        }
    }
}

fn rooms_table(config: &AdminConfig, rooms: &QosRooms) -> Markup {
    html! {
        (node_statuses(&rooms.nodes))
        @if rooms.rooms.is_empty() {
            p class="text-sm text-neutral-500" { "No live rooms match." }
        } @else {
            div class="table-scroll overflow-x-auto rounded-lg border border-neutral-200 bg-white" {
                table class="min-w-full divide-y divide-neutral-200" {
                    thead class="bg-neutral-50" { tr { @for header in ["Room", "Server", "People", "Sessions", "Premium streams", "Highest step", "Mode"] { th class=(TH_CLASS) { (header) } } } }
                    tbody class="divide-y divide-neutral-200" {
                        @for room in &rooms.rooms {
                            (room_row(config, room))
                        }
                    }
                }
            }
        }
    }
}

fn room_row(config: &AdminConfig, room: &QosRoom) -> Markup {
    html! {
        tr {
            td class=(TD_CLASS) {
                a class=(LINK_CLASS) href=(url(&config.base_path, &[("tab", "live"), ("room", &room.room)])) { (room.room) }
                @if room.dm { span class="ml-1 text-neutral-500" { "direct message" } }
            }
            td class=(TD_CLASS) { (room.server_id) }
            td class=(TD_CLASS) { (room.users) }
            td class=(TD_CLASS) { (room.sessions) }
            td class=(TD_CLASS) { (room.premium_streams) }
            td class=(TD_CLASS) { (level_label(&room.highest_ladder_level)) }
            td class=(TD_CLASS) { (if room.modes.is_empty() { "-".to_owned() } else { room.modes.join(", ") }) }
        }
    }
}

fn session_scope(session: &QosSession) -> String {
    session.channel_id.as_deref().map_or_else(
        || "global".to_owned(),
        |channel| format!("channel:{channel}"),
    )
}

fn session_card(
    config: &AdminConfig,
    acls: &[String],
    csrf_token: &str,
    session: &QosSession,
) -> Markup {
    let base = &config.base_path;
    let subject = format!("user:{}", session.user_id);
    let scope = session_scope(session);
    html! {
        div class="rounded-lg border border-neutral-200 bg-white p-4" {
            div class="mb-2 flex flex-wrap items-center gap-x-4 gap-y-1 text-sm" {
                a class=(LINK_CLASS) href={(base) "/users/" (session.user_id)} { (session.user_id) }
                span { "Connection " (session.connection_id) }
                span { "Room " (session.room) " on " (session.server_id) }
                span { "Tier " (session.tier) ", class " (session.class) ", mode " (session.mode) }
                span class="text-neutral-500" { "Policy " (session.version.epoch) ":" (session.version.hlc) " " (session.digest) }
                span class="text-neutral-500" {
                    "Client " (session.client_class)
                    (if session.negotiated { ", takes server limits" } else { ", older client" })
                }
            }
            div class="table-scroll overflow-x-auto" {
                table class="min-w-full divide-y divide-neutral-200" {
                    thead { tr { @for header in ["Source", "Codec", "Step", "Strikes", "Limit", "Layer", "Granted", "Measured", "Frame rate", "Size", "Grade"] { th class=(TH_CLASS) { (header) } } } }
                    tbody class="divide-y divide-neutral-100" {
                        @for source in &session.sources {
                            @let rows = source.layers.len().max(1);
                            @for index in 0..rows {
                                tr {
                                    @if index == 0 {
                                        td class=(TD_CLASS) {
                                            (source_label(&source.source))
                                            @if source.premium { span class="ml-1 text-neutral-500" { "premium grant" } }
                                        }
                                        td class=(TD_CLASS) {
                                            (source.codec)
                                            @if source.opaque { " " span class="text-neutral-500" { "fully encrypted" } }
                                        }
                                        td class=(TD_CLASS) {
                                            (level_label(&source.level))
                                            @if let Some(cause) = &source.cause { " " span class="text-neutral-500" { (cause) } }
                                            @if source.attested_over { " " span class="text-neutral-500" { "viewers saw a larger size" } }
                                        }
                                        td class=(TD_CLASS) {
                                            (source.strikes.total())
                                            @if let Some(until) = source.strikes.blocked_until_ms { ", blocked until " (format_ms(until)) }
                                        }
                                        td class=(TD_CLASS) {
                                            (kbps(Some(source.limits.max_bitrate_bps))) ", " (source.limits.max_framerate) " fps, "
                                            (pixels(Some(source.limits.max_pixels)))
                                        }
                                    } @else {
                                        td {} td {} td {} td {} td {}
                                    }
                                    @match source.layers.get(index) {
                                        Some(layer) => {
                                            td class=(TD_CLASS) { (layer.rid) }
                                            td class=(TD_CLASS) { (kbps(Some(layer.granted_bps))) ", " (layer.granted_framerate) " fps, " (pixels(Some(layer.granted_pixels))) }
                                        }
                                        None => {
                                            td class=(TD_CLASS) colspan="2" { "No layers" }
                                        }
                                    }
                                    @if index == 0 {
                                        @match &source.observed {
                                            Some(observed) => {
                                                td class=(TD_CLASS) {
                                                    (kbps(Some(observed.bps)))
                                                    @if observed.dropped_permille > 0 { ", " (observed.dropped_permille) " per mille dropped" }
                                                }
                                                td class=(TD_CLASS) { (observed.framerate) " fps" }
                                                td class=(TD_CLASS) { (pixels(observed.verified_pixels)) }
                                                td class=(TD_CLASS) { (observed.grade) }
                                            }
                                            None => {
                                                td class=(TD_CLASS) colspan="4" { "Not measured yet" }
                                            }
                                        }
                                    } @else {
                                        td {} td {} td {} td {}
                                    }
                                }
                            }
                        }
                    }
                }
            }
            p class="mt-2 text-sm text-neutral-700" {
                "Microphone up to " (kbps(session.audio.mic_max_bitrate_bps))
                ", screen share audio up to " (kbps(session.audio.screen_audio_max_bitrate_bps))
                ", resolution trust " (session.trust)
                ", turned off: " (denied_sources(session.deny))
                ", watching " (session.watching)
            }
            div class="mt-3 flex flex-wrap items-end gap-3" {
                @if acl::has_permission(acls, acl::VOICE_QOS_RULE_CREATE) {
                    a class=(LINK_CLASS) href=(url(base, &[("tab", "rules"), ("subject", &subject), ("scope", &scope), ("preset", "cap_stream")])) { "Cap this streamer" }
                    a class=(LINK_CLASS) href=(url(base, &[("tab", "rules"), ("subject", &subject), ("scope", &scope), ("preset", "stop_stream")])) { "Stop this stream" }
                }
                @if acl::has_permission(acls, acl::VOICE_QOS_LIVE_ACT) {
                    form method="post" action={(base) (QOS_PATH) "?action=live_action"} class="flex flex-wrap items-end gap-2" {
                        (csrf_input(csrf_token))
                        input type="hidden" name="user_id" value=(session.user_id);
                        input type="hidden" name="room" value=(session.room);
                        div class="flex flex-col gap-1" {
                            label for={"live_action_" (session.connection_id)} class=(LABEL_CLASS) { "Action" }
                            select id={"live_action_" (session.connection_id)} name="live_action" class=(FORM_SELECT_CLASS) {
                                option value="reset_strikes" { "Reset strikes" }
                                option value="clear_ladder" { "Clear the ladder" }
                            }
                        }
                        (reason_field(&format!("live_reason_{}", session.connection_id)))
                        (secondary_button("Apply"))
                    }
                }
            }
        }
    }
}

fn premium_tab(config: &AdminConfig, params: &VoiceQosPageParams<'_>) -> Markup {
    let Some(premium) = &params.premium else {
        return html! {};
    };
    html! {
        div class="flex justify-end" { (refresh_link(&url(&config.base_path, &[("tab", "premium")]))) }
        (node_statuses(&premium.nodes))
        @if premium.streams.is_empty() {
            p class="text-sm text-neutral-500" { "No streams run above the standard tier right now." }
        } @else {
            div class="table-scroll overflow-x-auto rounded-lg border border-neutral-200 bg-white" {
                table class="min-w-full divide-y divide-neutral-200" {
                    thead class="bg-neutral-50" { tr { @for header in ["Person", "Room", "Source", "Tier", "Codec", "Granted", "Measured", "Frame rate", "Size", "Grade", "Step", "Strikes"] { th class=(TH_CLASS) { (header) } } } }
                    tbody class="divide-y divide-neutral-200" {
                        @for stream in &premium.streams {
                            tr {
                                td class=(TD_CLASS) { a class=(LINK_CLASS) href=(url(&config.base_path, &[("tab", "live"), ("user_id", &stream.user_id)])) { (stream.user_id) } }
                                td class=(TD_CLASS) { (stream.room) }
                                td class=(TD_CLASS) {
                                    (source_label(&stream.source))
                                    @if stream.premium { span class="ml-1 text-neutral-500" { "premium grant" } }
                                }
                                td class=(TD_CLASS) {
                                    (stream.tier)
                                    @if let Some(until) = stream.hold_until_ms { span class="ml-1 text-neutral-500" { "earlier grant kept until " (format_ms(until)) } }
                                }
                                td class=(TD_CLASS) { (stream.codec) }
                                td class=(TD_CLASS) { (kbps(Some(stream.granted_bps))) ", " (stream.granted_framerate) " fps, " (pixels(Some(stream.granted_pixels))) }
                                td class=(TD_CLASS) { (kbps(stream.observed_bps)) }
                                td class=(TD_CLASS) { (stream.observed_framerate.map_or_else(|| "-".to_owned(), |fps| format!("{fps} fps"))) }
                                td class=(TD_CLASS) { (pixels(stream.observed_pixels)) }
                                td class=(TD_CLASS) { (stream.size_grade.as_deref().unwrap_or("-")) }
                                td class=(TD_CLASS) {
                                    (level_label(&stream.level))
                                    @if let Some(cause) = &stream.cause { " " span class="text-neutral-500" { (cause) } }
                                }
                                td class=(TD_CLASS) { (stream.strikes.total()) }
                            }
                        }
                    }
                }
            }
        }
    }
}

fn events_tab(config: &AdminConfig, params: &VoiceQosPageParams<'_>) -> Markup {
    let query = params.query;
    html! {
        form method="get" action={(config.base_path) (QOS_PATH)} class="grid grid-cols-1 gap-3 sm:grid-cols-5 sm:items-end" {
            input type="hidden" name="tab" value="events";
            (text_field("user_id", "User ID", q(query.user_id.as_ref()), ""))
            (text_field("guild_id", "Guild ID", q(query.guild_id.as_ref()), ""))
            (text_field("channel_id", "Channel ID", q(query.channel_id.as_ref()), ""))
            (text_field("since", "Since", q(query.since.as_ref()), "2026-11-19T00:00:00Z"))
            div { (submit_button("Show events")) }
        }
        p class="text-sm text-neutral-500" { "Fill in one of user, guild or channel. Events are kept for 30 days." }
        @if let Some(events) = &params.events {
            @if events.events.is_empty() {
                p class="text-sm text-neutral-500" { "No events." }
            } @else {
                div class="table-scroll overflow-x-auto rounded-lg border border-neutral-200 bg-white" {
                    table class="min-w-full divide-y divide-neutral-200" {
                        thead class="bg-neutral-50" { tr { @for header in ["When", "Person", "Room", "Source", "Step", "Reason", "Measured", "Limits"] { th class=(TH_CLASS) { (header) } } } }
                        tbody class="divide-y divide-neutral-200" {
                            @for event in &events.events {
                                tr {
                                    td class=(TD_CLASS) { (format_ms(event.at)) }
                                    td class=(TD_CLASS) { a class=(LINK_CLASS) href={(config.base_path) "/users/" (event.user_id)} { (event.user_id) } }
                                    td class=(TD_CLASS) { (event.room) " on " (event.server_id) }
                                    td class=(TD_CLASS) { (source_label(&event.source)) }
                                    td class=(TD_CLASS) {
                                        (event.kind)
                                        @if let (Some(from), Some(to)) = (&event.from, &event.to) { ", " (level_label(from)) " to " (level_label(to)) }
                                        @if !event.applied { " " span class="text-neutral-500" { "observed only" } }
                                    }
                                    td class=(TD_CLASS) { (event.reason) }
                                    td class=(TD_CLASS) {
                                        (kbps(Some(event.measured.bps))) ", " (event.measured.fps) " fps"
                                        @if let Some(pixels) = event.measured.pixels { ", " (pixels) " pixels" }
                                    }
                                    td class=(TD_CLASS) { (counts(&event.limits)) }
                                }
                            }
                        }
                    }
                }
            }
        }
    }
}

pub fn format_ms(ms: i64) -> String {
    time::OffsetDateTime::from_unix_timestamp_nanos(i128::from(ms) * 1_000_000)
        .ok()
        .and_then(|at| {
            at.format(&time::format_description::well_known::Rfc3339)
                .ok()
        })
        .unwrap_or_else(|| ms.to_string())
}

fn counts(map: &std::collections::BTreeMap<String, i64>) -> String {
    if map.is_empty() {
        return "-".to_owned();
    }
    map.iter()
        .map(|(key, value)| format!("{key} {value}"))
        .collect::<Vec<_>>()
        .join(", ")
}

fn summary_card(summary: &QosSummary) -> Markup {
    let item = |label: &str, value: String| {
        html! {
            div class="rounded-lg border border-neutral-200 bg-neutral-50 p-3" {
                div class="text-xs text-neutral-600" { (label) }
                div class="text-sm font-semibold text-neutral-900" { (value) }
            }
        }
    };
    html! {
        div class="grid grid-cols-2 gap-3 md:grid-cols-4" {
            (item("Voice servers answering", format!("{} of {}", summary.nodes_reachable, summary.nodes_total)))
            (item("Servers by mode", counts(&summary.nodes_by_mode)))
            (item("Frozen servers", format!("{} ({} frozen on the server)", summary.frozen_nodes, summary.local_freezes)))
            (item("Servers behind on their policy", summary.nodes_out_of_step.to_string()))
            (item("Active rules", summary.active_rules.to_string()))
            (item("Sessions by tier", counts(&summary.sessions_by_tier)))
            (item("Sessions by class", counts(&summary.sessions_by_class)))
            (item("Sources by step", counts(&summary.sources_by_level)))
            (item("Sessions pushed again at the last check", summary.drift_sessions.to_string()))
            (item("Pushes waiting to retry", opt_num(summary.outbox_depth)))
        }
    }
}

fn nodes_tab(config: &AdminConfig, acls: &[String], params: &VoiceQosPageParams<'_>) -> Markup {
    let can_update = acl::has_permission(acls, acl::VOICE_QOS_NODE_UPDATE);
    html! {
        p class="text-sm text-neutral-500" { "This view refreshes every 10 seconds." }
        @if let Some(summary) = &params.summary {
            (summary_card(summary))
        }
        @if let Some(nodes) = &params.nodes {
            @if nodes.nodes.is_empty() {
                p class="text-sm text-neutral-500" { "No Fluxer voice servers are registered." }
            }
            @for node in &nodes.nodes {
                (node_card(config, params.csrf_token, node, can_update))
            }
        }
        @if can_update {
            (card_with_header("Reconcile now", html! {
                form method="post" action={(config.base_path) (QOS_PATH) "?action=reconcile"} class="grid grid-cols-1 gap-3 sm:grid-cols-3 sm:items-end" {
                    (csrf_input(params.csrf_token))
                    (text_field("scope", "Scope", "all", "all, node:<server_id>, user:123, guild:123 or channel:123"))
                    (reason_field("reconcile_reason"))
                    div { (submit_button("Reconcile")) }
                }
            }))
        }
    }
}

fn frozen_text(node: &QosNode) -> String {
    match node.frozen_by.as_deref() {
        Some("local") => {
            "Frozen on the server. Only an unfreeze on the server lifts it.".to_owned()
        }
        Some("node") => "Frozen from this panel or the API".to_owned(),
        Some(other) => format!("Frozen by {other}"),
        None => "Not frozen".to_owned(),
    }
}

fn json_map(map: Option<&serde_json::Map<String, serde_json::Value>>) -> String {
    match map {
        Some(map) if !map.is_empty() => map
            .iter()
            .map(|(key, value)| format!("{key} {}", json_value(value)))
            .collect::<Vec<_>>()
            .join(", "),
        _ => "-".to_owned(),
    }
}

fn node_card(config: &AdminConfig, csrf_token: &str, node: &QosNode, can_update: bool) -> Markup {
    let policy = &node.policy;
    let budget = |value: Option<i64>| {
        value
            .map(|bps| (bps / 1000).to_string())
            .unwrap_or_default()
    };
    let setting = |map: &std::collections::BTreeMap<String, i64>, key: &str| {
        map.get(key).map(i64::to_string).unwrap_or_default()
    };
    html! {
        (card_with_header(&format!("{} in {}", node.server_id, node.region_id), html! {
            dl class="grid grid-cols-1 gap-x-6 gap-y-2 text-sm sm:grid-cols-2" {
                div { dt class="text-neutral-500" { "Status" } dd { (node.status) @if let Some(e) = &node.error { " (" (e) ")" } } }
                div { dt class="text-neutral-500" { "Mode" } dd { (node.mode.as_deref().unwrap_or("unknown")) ", started as " (node.env_mode.as_deref().unwrap_or("unknown")) } }
                div { dt class="text-neutral-500" { "Freeze" } dd { (frozen_text(node)) } }
                div { dt class="text-neutral-500" { "Capabilities" } dd { (if node.capabilities.is_empty() { "none".to_owned() } else { node.capabilities.join(", ") }) } }
                div { dt class="text-neutral-500" { "Node policy digest" } dd { (node.node_digest.as_deref().unwrap_or("-")) } }
                div { dt class="text-neutral-500" { "Policy applied" } dd {
                    (match node.policy_in_step { Some(true) => "Yes", Some(false) => "Not yet", None => "Unknown" })
                    @if let Some(version) = &policy.version { span class="text-neutral-500" { ", stored version " (version.epoch) ":" (version.hlc) } }
                } }
                div { dt class="text-neutral-500" { "Sessions pushed again at the last check" } dd {
                    (opt_num(node.drift_sessions))
                    @if let Some(at) = &node.drift_checked_at { span class="text-neutral-500" { ", " (at) } }
                } }
                div { dt class="text-neutral-500" { "Rooms" } dd { (opt_num(node.rooms)) } }
                div { dt class="text-neutral-500" { "Sessions" } dd { (counts(&node.sessions_by_tier)) } }
                div { dt class="text-neutral-500" { "Sessions by class" } dd { (counts(&node.sessions_by_class)) } }
                div { dt class="text-neutral-500" { "Sources by step" } dd { (counts(&node.sources_by_level)) } }
                div { dt class="text-neutral-500" { "Newest event" } dd { (opt_num(node.last_event_seq)) } }
                div { dt class="text-neutral-500" { "Bounds" } dd { (json_map(node.bounds.as_ref())) } }
                div { dt class="text-neutral-500" { "Applied policy" } dd { (json_map(node.applied_policy.as_ref())) } }
                div { dt class="text-neutral-500" { "Budgets" } dd { "Egress " (kbps(policy.egress_budget_bps)) ", ingress " (kbps(policy.ingress_budget_bps)) } }
            }
            @if can_update {
                form method="post" action={(config.base_path) (QOS_PATH) "?action=update_node"} class="mt-4 space-y-3" {
                    (csrf_input(csrf_token))
                    input type="hidden" name="server_id" value=(node.server_id);
                    input type="hidden" name="freeze_field" value="1";
                    div class="grid grid-cols-1 gap-3 sm:grid-cols-4" {
                        (select_field("node_mode", "Mode ceiling", &[("", "Server default"), ("off", "Off"), ("observe", "Observe"), ("hint", "Hint"), ("enforce", "Enforce")], policy.mode.as_deref().unwrap_or("")))
                        (text_field("egress_budget_kbps", "Egress budget (kbit/s)", &budget(policy.egress_budget_bps), "Server default"))
                        (text_field("ingress_budget_kbps", "Ingress budget (kbit/s)", &budget(policy.ingress_budget_bps), "Server default"))
                        (text_field("attestation_streams_max", "Attested streams at most", &opt_num(policy.attestation_streams_max).replace('-', ""), "Server default"))
                        (text_field("protected_share_max", "Protected share at most (%)", &opt_num(policy.protected_share_max).replace('-', ""), "Server default"))
                        @for item in NODE_RESERVES {
                            (text_field(item.key, item.label, &setting(&policy.reserves, item.key), "Server default"))
                        }
                        @for item in NODE_THRESHOLDS {
                            (text_field(item.key, item.label, &setting(&policy.thresholds, item.key), "Server default"))
                        }
                    }
                    (checkbox("clear_thresholds", "true", "Use the server defaults for every threshold and timing", false))
                    (checkbox("clear_reserves", "true", "Use the server defaults for both reserves", false))
                    (checkbox("freeze", "true", "Freeze every ladder on this server", policy.frozen))
                    (reason_field(&format!("node_reason_{}", node.server_id)))
                    (submit_button("Save policy"))
                }
            }
        }))
    }
}
