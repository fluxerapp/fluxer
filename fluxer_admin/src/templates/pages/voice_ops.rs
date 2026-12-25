// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::{
    acl,
    api::types::{
        OpsAutobalance, OpsCanary, OpsJob, OpsJobResult, OpsJobRooms, OpsJobs, OpsNode, OpsNodes,
        OpsPins, OpsPlan,
    },
    config::AdminConfig,
    middleware::auth::AuthContext,
    routes::voice_ops::{
        EXCLUDE_LISTS, OPS_PATH, OPS_PREVIEW_PATH, PACE_KEYS, PIN_EXPIRY_CHOICES, SELECTOR_LISTS,
        VoiceOpsQuery, WEIGHT_KEYS,
    },
    templates::{
        components::{
            auto_refresh::auto_refresh,
            error_display::error_alert,
            form::{
                FORM_INPUT_CLASS, FORM_SELECT_CLASS, csrf_input, danger_button, secondary_button,
                secondary_button_link, submit_button,
            },
            page_container::{card_with_header, page_header},
        },
        layout::admin_layout,
    },
};
use maud::{Markup, html};

const JOB_REFRESH_MS: u32 = 5_000;
const LABEL_CLASS: &str = "text-sm font-medium text-neutral-700";
const TH_CLASS: &str = "whitespace-nowrap px-3 py-2 text-left text-xs font-medium text-neutral-600";
const TD_CLASS: &str = "px-3 py-2 align-top text-sm text-neutral-900";
const LINK_CLASS: &str = "text-blue-600 hover:underline";
const NOTE_CLASS: &str =
    "rounded-lg border border-amber-200 bg-amber-50 px-4 py-3 text-sm text-amber-900";

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum OpsTab {
    Nodes,
    Jobs,
    Move,
    Pins,
    Canary,
    Autobalance,
}

impl OpsTab {
    pub const ALL: [OpsTab; 6] = [
        OpsTab::Nodes,
        OpsTab::Jobs,
        OpsTab::Move,
        OpsTab::Pins,
        OpsTab::Canary,
        OpsTab::Autobalance,
    ];

    pub fn parse(raw: &str) -> Option<Self> {
        Self::ALL.iter().copied().find(|tab| tab.id() == raw)
    }

    pub fn id(self) -> &'static str {
        match self {
            OpsTab::Nodes => "nodes",
            OpsTab::Jobs => "jobs",
            OpsTab::Move => "move",
            OpsTab::Pins => "pins",
            OpsTab::Canary => "canary",
            OpsTab::Autobalance => "autobalance",
        }
    }

    pub fn label(self) -> &'static str {
        match self {
            OpsTab::Nodes => "Nodes",
            OpsTab::Jobs => "Jobs",
            OpsTab::Move => "New move",
            OpsTab::Pins => "Pins",
            OpsTab::Canary => "Canary",
            OpsTab::Autobalance => "Autobalance",
        }
    }
}

pub struct VoiceOpsPageParams<'a> {
    pub tab: OpsTab,
    pub csrf_token: &'a str,
    pub query: &'a VoiceOpsQuery,
    pub error: Option<String>,
    pub nodes: Option<OpsNodes>,
    pub jobs: Option<OpsJobs>,
    pub job: Option<OpsJob>,
    pub job_rooms: Option<OpsJobRooms>,
    pub pins: Option<OpsPins>,
    pub canary: Option<OpsCanary>,
    pub autobalance: Option<OpsAutobalance>,
    pub action_id: String,
}

impl<'a> VoiceOpsPageParams<'a> {
    pub fn new(tab: OpsTab, csrf_token: &'a str, query: &'a VoiceOpsQuery) -> Self {
        Self {
            tab,
            csrf_token,
            query,
            error: None,
            nodes: None,
            jobs: None,
            job: None,
            job_rooms: None,
            pins: None,
            canary: None,
            autobalance: None,
            action_id: String::new(),
        }
    }
}

fn url(base: &str, pairs: &[(&str, &str)]) -> String {
    let mut out = format!("{base}{OPS_PATH}");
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
pub enum OpsLinkTarget<'a> {
    User(&'a str),
    Guild(&'a str),
    Channel(&'a str),
}

pub fn voice_operations_link(
    config: &AdminConfig,
    acls: &[String],
    target: OpsLinkTarget<'_>,
) -> Markup {
    if !acl::has_permission(acls, acl::VOICE_OPS_MOVE_RUN) {
        return html! {};
    }
    let (key, id) = match target {
        OpsLinkTarget::User(id) => ("users", id),
        OpsLinkTarget::Guild(id) => ("guilds", id),
        OpsLinkTarget::Channel(id) => ("channels", id),
    };
    html! {
        p class="text-sm text-neutral-600" data-voice-operations-link="" {
            a class=(LINK_CLASS) href=(url(&config.base_path, &[("tab", "move"), (key, id)])) { "Move these calls" }
        }
    }
}

pub fn state_label(state: &str) -> &'static str {
    match state {
        "active" => "active",
        "cordoned" => "cordoned",
        "draining" => "draining",
        "drained" => "drained",
        "maintenance" => "in maintenance",
        _ => "in an unknown state",
    }
}

pub fn job_state_label(state: &str) -> &'static str {
    match state {
        "planned" => "Planned",
        "running" => "Running",
        "paused" => "Paused",
        "cancelling" => "Cancelling",
        "done" => "Done",
        "cancelled" => "Cancelled",
        "failed" => "Failed",
        _ => "Unknown",
    }
}

pub fn job_kind_label(kind: &str) -> &'static str {
    match kind {
        "drain" => "Drain",
        "move" => "Move",
        "rebalance" => "Rebalance",
        "collapse" => "Gather",
        _ => "Job",
    }
}

pub fn control_done(control: &str) -> &'static str {
    match control {
        "pause" => "Job paused. Moves already under way will finish",
        "resume" => "Job resumed",
        "cancel" => "Job cancelled",
        "revert" => "A job to move everything back has started",
        _ => "Done",
    }
}

fn percent_text(percent: f64) -> String {
    if (percent - percent.round()).abs() < 0.05 {
        format!("{} %", percent.round())
    } else {
        format!("{percent:.1} %")
    }
}

pub fn breaker_text(job: &OpsJob) -> Option<String> {
    let breaker = job.breaker.as_ref()?;
    Some(match breaker.reason.as_str() {
        "fell_back" => format!(
            "Paused because {} of moves fell back",
            percent_text(breaker.percent)
        ),
        "fresh_group" => "Paused because a call needed a new encryption group".to_owned(),
        "target_failures" => format!(
            "Paused because {} of moves to {} failed",
            percent_text(breaker.percent),
            breaker.target.as_deref().unwrap_or("one server")
        ),
        "no_capacity" => format!(
            "Paused until a server has room for the stage on {}. It goes on by itself once one does",
            breaker.target.as_deref().unwrap_or("this server")
        ),
        _ => "Paused by its breaker".to_owned(),
    })
}

pub fn progress_text(job: &OpsJob) -> String {
    format!(
        "Calls moved: {} of {}",
        job.counters.rooms_done, job.counters.rooms_total
    )
}

fn duration_text(seconds: i64) -> String {
    match seconds {
        0 => "under a second".to_owned(),
        1..=89 => format!("about {seconds} seconds"),
        _ => format!("about {} minutes", (seconds + 30) / 60),
    }
}

fn opt_num(value: Option<i64>) -> String {
    value.map_or_else(|| "-".to_owned(), |value| value.to_string())
}

fn utilisation(node: &OpsNode) -> String {
    node.utilisation_permille
        .map_or_else(|| "-".to_owned(), |permille| format!("{} %", permille / 10))
}

fn text_field(name: &str, label: &str, value: &str, placeholder: &str) -> Markup {
    let id = format!("ops-{name}");
    html! {
        div class="flex flex-col gap-1" {
            label for=(id) class=(LABEL_CLASS) { (label) }
            input type="text" id=(id) name=(name) value=(value) placeholder=(placeholder) class=(FORM_INPUT_CLASS);
        }
    }
}

fn select_field(name: &str, label: &str, options: &[(&str, &str)], selected: &str) -> Markup {
    let id = format!("ops-{name}");
    html! {
        div class="flex flex-col gap-1" {
            label for=(id) class=(LABEL_CLASS) { (label) }
            select id=(id) name=(name) class=(FORM_SELECT_CLASS) {
                @for (value, text) in options {
                    option value=(value) selected[*value == selected] { (text) }
                }
            }
        }
    }
}

fn checkbox(name: &str, label: &str, checked: bool) -> Markup {
    html! {
        label class="flex items-center gap-2 text-sm text-neutral-700" {
            input type="checkbox" name=(name) value="on" checked[checked];
            (label)
        }
    }
}

fn reason_field(id: &str) -> Markup {
    html! {
        div class="flex flex-col gap-1" {
            label for=(id) class=(LABEL_CLASS) { "Audit log reason" }
            input type="text" id=(id) name="audit_log_reason" required maxlength="512" class=(FORM_INPUT_CLASS);
        }
    }
}

fn tab_nav(config: &AdminConfig, active: OpsTab, acls: &[String]) -> Markup {
    html! {
        nav aria-label="Voice operations sections" class="table-scroll mb-6 flex gap-1 overflow-x-auto border-b border-neutral-200" {
            @for tab in OpsTab::ALL {
                @if crate::routes::voice_ops::tab_visible(tab, acls) {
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
        (page_header("Voice operations", None))
        (error_alert("You don't have access to any voice operations view."))
    };
    admin_layout(
        config,
        auth,
        "Voice operations",
        "voice-operations",
        None,
        content,
    )
}

pub fn voice_ops_page(
    config: &AdminConfig,
    auth: &AuthContext,
    params: &VoiceOpsPageParams<'_>,
) -> Markup {
    let acls = auth.acls();
    let job_running = params
        .job
        .as_ref()
        .is_some_and(|job| matches!(job.state.as_str(), "planned" | "running" | "cancelling"));
    let content = html! {
        (page_header(
            "Voice operations",
            Some("Drain voice servers and move calls between them while they run"),
        ))
        (tab_nav(config, params.tab, acls))
        @if let Some(error) = &params.error {
            div class="mb-4" { (error_alert(error)) }
        }
        div class="space-y-6" {
            @match params.tab {
                OpsTab::Nodes => (nodes_tab(config, acls, params)),
                OpsTab::Jobs => (jobs_tab(config, acls, params)),
                OpsTab::Move => (move_tab(config, params)),
                OpsTab::Pins => (pins_tab(config, acls, params)),
                OpsTab::Canary => (canary_tab(config, acls, params)),
                OpsTab::Autobalance => (autobalance_tab(config, acls, params)),
            }
        }
        (auto_refresh(params.tab == OpsTab::Jobs && job_running, JOB_REFRESH_MS))
    };
    admin_layout(
        config,
        auth,
        "Voice operations",
        "voice-operations",
        None,
        content,
    )
}

fn post_action(config: &AdminConfig, action: &str) -> String {
    format!("{}{OPS_PATH}?action={action}", config.base_path)
}

fn moves_switch(config: &AdminConfig, params: &VoiceOpsPageParams<'_>, nodes: &OpsNodes) -> Markup {
    html! {
        form method="post" action=(post_action(config, "moves")) class="grid grid-cols-1 gap-3 sm:grid-cols-3 sm:items-end" {
            (csrf_input(params.csrf_token))
            (select_field("moves", "Moving calls between servers", &[
                ("on", "On"),
                ("off", "Off"),
            ], if nodes.moves_enabled { "off" } else { "on" }))
            (reason_field("moves-reason"))
            div { (submit_button("Save")) }
        }
    }
}

fn fleet_notes(nodes: &OpsNodes) -> Markup {
    html! {
        @if !nodes.moves_enabled {
            div class=(NOTE_CLASS) role="status" {
                "Moving calls is turned off. A drain can only wait for calls to end, and a server that stops closes its calls at its deadline."
            }
        }
        @if !nodes.api_ready {
            div class=(NOTE_CLASS) role="status" {
                @if nodes.lagging_api_pods.is_empty() {
                    "No API server has reported a build that can move calls yet."
                } @else {
                    "These API servers can't move calls yet: " (nodes.lagging_api_pods.join(", "))
                }
            }
        }
    }
}

fn nodes_tab(config: &AdminConfig, acls: &[String], params: &VoiceOpsPageParams<'_>) -> Markup {
    let can_update = acl::has_permission(acls, acl::VOICE_OPS_NODE_UPDATE);
    let can_drain = acl::has_permission(acls, acl::VOICE_OPS_DRAIN_RUN);
    html! {
        div class="flex justify-end" { (secondary_button_link("Refresh", &url(&config.base_path, &[("tab", "nodes")]))) }
        @if let Some(nodes) = &params.nodes {
            (fleet_notes(nodes))
            @if can_update { (moves_switch(config, params, nodes)) }
            @if nodes.nodes.is_empty() {
                p class="text-sm text-neutral-500" { "No Fluxer voice servers are registered." }
            }
            div class="table-scroll overflow-x-auto" {
                table class="min-w-full divide-y divide-neutral-200" {
                    thead { tr {
                        th class=(TH_CLASS) { "Server" }
                        th class=(TH_CLASS) { "State" }
                        th class=(TH_CLASS) { "Build" }
                        th class=(TH_CLASS) { "Labels" }
                        th class=(TH_CLASS) { "Use" }
                        th class=(TH_CLASS) { "Sessions" }
                        th class=(TH_CLASS) { "Rooms" }
                        th class=(TH_CLASS) { "Links" }
                        th class=(TH_CLASS) { "Jobs" }
                    } }
                    tbody class="divide-y divide-neutral-100" {
                        @for node in &nodes.nodes {
                            tr {
                                td class=(TD_CLASS) {
                                    (node.server_id) br; span class="text-neutral-500" { (node.region_id) }
                                    @if node.canary { br; span class="text-neutral-500" { "Canary" } }
                                }
                                td class=(TD_CLASS) {
                                    "Server is " (state_label(&node.admin_state))
                                    @if node.self_draining { br; span class="text-neutral-500" { "Stopping by itself" } }
                                    @if !node.up { br; span class="text-neutral-500" { "Not answering" } }
                                    @if let Some(reason) = &node.admin_state_reason { br; span class="text-neutral-500" { (reason) } }
                                }
                                td class=(TD_CLASS) { (node.build.as_deref().unwrap_or("-")) }
                                td class=(TD_CLASS) { (if node.labels.is_empty() { "-".to_owned() } else { node.labels.join(", ") }) }
                                td class=(TD_CLASS) { (utilisation(node)) }
                                td class=(TD_CLASS) { (opt_num(node.sessions)) " of " (opt_num(node.sessions_max)) }
                                td class=(TD_CLASS) { (opt_num(node.rooms)) ", " (opt_num(node.spanned_rooms)) " shared" }
                                td class=(TD_CLASS) { (opt_num(node.links)) }
                                td class=(TD_CLASS) {
                                    @for job_id in &node.running_jobs {
                                        a class=(LINK_CLASS) href=(url(&config.base_path, &[("tab", "jobs"), ("job_id", job_id)])) { (job_id) } " "
                                    }
                                }
                            }
                        }
                    }
                }
            }
            @if can_update || can_drain {
                @for node in &nodes.nodes {
                    (node_actions(config, params, node, nodes.moves_enabled, can_update, can_drain))
                }
            }
        }
    }
}

fn node_actions(
    config: &AdminConfig,
    params: &VoiceOpsPageParams<'_>,
    node: &OpsNode,
    moves_enabled: bool,
    can_update: bool,
    can_drain: bool,
) -> Markup {
    let id = &node.server_id;
    html! {
        (card_with_header(&format!("{id} in {}", node.region_id), html! {
            div class="space-y-4" {
                @if can_update {
                    form method="post" action=(post_action(config, "node_state")) class="grid grid-cols-1 gap-3 sm:grid-cols-3 sm:items-end" {
                        (csrf_input(params.csrf_token))
                        input type="hidden" name="server_id" value=(id);
                        (select_field("state", "Set the server to", &[
                            ("cordoned", "Cordoned, no new calls"),
                            ("active", "Active"),
                            ("maintenance", "Maintenance, only once drained"),
                        ], if node.admin_state == "active" { "cordoned" } else { "active" }))
                        (reason_field(&format!("state-reason-{id}")))
                        div { (submit_button("Change state")) }
                    }
                }
                @if can_drain {
                    form method="post" action=(post_action(config, "drain")) class="grid grid-cols-1 gap-3 sm:grid-cols-4 sm:items-end" {
                        (csrf_input(params.csrf_token))
                        input type="hidden" name="server_id" value=(id);
                        input type="hidden" name="action_id" value=(drain_action_id(&params.action_id, id));
                        (select_field("mode", "Calls on it", if moves_enabled {
                            &[("move", "Move them off"), ("wait", "Wait for them to end")][..]
                        } else {
                            &[("wait", "Wait for them to end")][..]
                        }, if moves_enabled { "move" } else { "wait" }))
                        @if moves_enabled {
                            (select_field("target_kind", "Move them to", &[("auto", "Best servers, same region first"), ("nodes", "These servers"), ("pool", "A pool"), ("region", "A region")], "auto"))
                            (text_field("target_value", "Servers, pool or region", "", "fra-2, fra-3"))
                            div class="flex items-end" { (checkbox("allow_cross_region", "Use the nearest other region when its own is full", true)) }
                        }
                        (text_field("deadline_minutes", "Deadline in minutes", "", "None"))
                        (select_field("on_deadline", "At the deadline", &[("rejoin", "Reconnect who is left"), ("leave", "Disconnect who is left")], "rejoin"))
                        (reason_field(&format!("drain-reason-{id}")))
                        div { (danger_button(if moves_enabled { "Drain and move calls" } else { "Drain" })) }
                    }
                    form method="post" action=(post_action(config, "evacuate")) class="grid grid-cols-1 gap-3 sm:grid-cols-3 sm:items-end" {
                        (csrf_input(params.csrf_token))
                        input type="hidden" name="server_id" value=(id);
                        p class="text-sm text-neutral-500" { "Closes every call on it at once and stops it. People reconnect to another server." }
                        (reason_field(&format!("evacuate-reason-{id}")))
                        div { (danger_button("Evacuate now")) }
                    }
                    @if node.admin_state != "active" {
                        form method="post" action=(post_action(config, "undrain")) class="grid grid-cols-1 gap-3 sm:grid-cols-3 sm:items-end" {
                            (csrf_input(params.csrf_token))
                            input type="hidden" name="server_id" value=(id);
                            (select_field("rebalance", "Then", &[
                                ("none", "Take new calls only"),
                                ("back", "Move back the calls the last drain moved"),
                                ("fleet", "Fill it from its region"),
                            ], "none"))
                            (reason_field(&format!("undrain-reason-{id}")))
                            div { (secondary_button("Undrain")) }
                        }
                    }
                }
            }
        }))
    }
}

pub fn drain_action_id(nonce: &str, server_id: &str) -> String {
    format!("{nonce}_{server_id}")
        .chars()
        .map(|c| {
            if c.is_ascii_alphanumeric() || c == '_' || c == '-' {
                c
            } else {
                '_'
            }
        })
        .take(64)
        .collect()
}

fn jobs_tab(config: &AdminConfig, acls: &[String], params: &VoiceOpsPageParams<'_>) -> Markup {
    let base = &config.base_path;
    html! {
        @if let Some(job) = &params.job {
            (job_card(config, acls, params, job))
        } @else {
            form method="get" action={(base) (OPS_PATH)} class="grid grid-cols-1 gap-3 sm:grid-cols-4 sm:items-end" {
                input type="hidden" name="tab" value="jobs";
                (select_field("state", "State", &[
                    ("", "Any"), ("running", "Running"), ("paused", "Paused"), ("planned", "Planned"),
                    ("done", "Done"), ("cancelled", "Cancelled"), ("failed", "Failed"),
                ], params.query.state.as_deref().unwrap_or("")))
                (select_field("kind", "Kind", &[
                    ("", "Any"), ("drain", "Drain"), ("move", "Move"), ("rebalance", "Rebalance"), ("collapse", "Gather"),
                ], params.query.kind.as_deref().unwrap_or("")))
                (text_field("node", "Voice server", params.query.node.as_deref().unwrap_or(""), "Any"))
                div { (submit_button("Filter")) }
            }
            @if let Some(jobs) = &params.jobs {
                @if jobs.jobs.is_empty() {
                    p class="text-sm text-neutral-500" { "No jobs match." }
                } @else {
                    div class="table-scroll overflow-x-auto" {
                        table class="min-w-full divide-y divide-neutral-200" {
                            thead { tr {
                                th class=(TH_CLASS) { "Job" }
                                th class=(TH_CLASS) { "Kind" }
                                th class=(TH_CLASS) { "State" }
                                th class=(TH_CLASS) { "Progress" }
                                th class=(TH_CLASS) { "Started by" }
                                th class=(TH_CLASS) { "Started" }
                            } }
                            tbody class="divide-y divide-neutral-100" {
                                @for job in &jobs.jobs {
                                    tr {
                                        td class=(TD_CLASS) { a class=(LINK_CLASS) href=(url(base, &[("tab", "jobs"), ("job_id", &job.job_id)])) { (job.job_id) } }
                                        td class=(TD_CLASS) { (job_kind_label(&job.kind)) }
                                        td class=(TD_CLASS) {
                                            (job_state_label(&job.state))
                                            @if let Some(text) = breaker_text(job) { br; span class="text-neutral-500" { (text) } }
                                        }
                                        td class=(TD_CLASS) { (progress_text(job)) }
                                        td class=(TD_CLASS) { (started_by(job)) }
                                        td class=(TD_CLASS) { (job.created_at) }
                                    }
                                }
                            }
                        }
                    }
                    @if let Some(cursor) = &jobs.next_cursor {
                        (secondary_button_link("Older jobs", &url(base, &[
                            ("tab", "jobs"),
                            ("state", params.query.state.as_deref().unwrap_or("")),
                            ("kind", params.query.kind.as_deref().unwrap_or("")),
                            ("node", params.query.node.as_deref().unwrap_or("")),
                            ("cursor", cursor),
                        ])))
                    }
                }
            }
        }
    }
}

fn started_by(job: &OpsJob) -> String {
    match (&job.actor_id, &job.actor_cause) {
        (Some(actor), _) => actor.clone(),
        (None, Some(cause)) => format!("System, {cause}"),
        (None, None) => "System".to_owned(),
    }
}

fn job_card(
    config: &AdminConfig,
    acls: &[String],
    params: &VoiceOpsPageParams<'_>,
    job: &OpsJob,
) -> Markup {
    let can_control = acl::has_permission(acls, acl::VOICE_OPS_JOB_CONTROL);
    let active = matches!(
        job.state.as_str(),
        "planned" | "running" | "paused" | "cancelling"
    );
    let controls: Vec<(&str, &str)> = match job.state.as_str() {
        "planned" | "running" => vec![("pause", "Pause"), ("cancel", "Cancel")],
        "paused" => vec![("resume", "Resume"), ("cancel", "Cancel")],
        "done" | "cancelled" | "failed" => vec![("revert", "Move everything back")],
        _ => Vec::new(),
    };
    let counters = &job.counters;
    html! {
        div class="flex justify-between" {
            (secondary_button_link("All jobs", &url(&config.base_path, &[("tab", "jobs")])))
            @if active { p class="text-sm text-neutral-500" { "This view refreshes every 5 seconds while the job runs." } }
        }
        (card_with_header(&format!("{} {}", job_kind_label(&job.kind), job.job_id), html! {
            dl class="grid grid-cols-1 gap-x-6 gap-y-2 text-sm sm:grid-cols-2" {
                div { dt class="text-neutral-500" { "State" } dd { (job_state_label(&job.state)) } }
                div { dt class="text-neutral-500" { "Progress" } dd { (progress_text(job)) } }
                @if let Some(text) = breaker_text(job) {
                    div { dt class="text-neutral-500" { "Breaker" } dd { (text) } }
                }
                div { dt class="text-neutral-500" { "People moved" } dd { (counters.participants_moved) ", " (counters.legacy_moved) " of them by reconnecting" } }
                div { dt class="text-neutral-500" { "Fell back or failed" } dd { (counters.fell_back) " people, " (counters.rooms_failed) " calls" } }
                div { dt class="text-neutral-500" { "Skipped" } dd { (counters.rooms_skipped) " calls" } }
                div { dt class="text-neutral-500" { "New encryption groups" } dd { (counters.fresh_groups) } }
                div { dt class="text-neutral-500" { "Started by" } dd { (started_by(job)) } }
                div { dt class="text-neutral-500" { "Reason" } dd { (job.reason) } }
                div { dt class="text-neutral-500" { "Selector" } dd {
                    (if job.selector_fields.is_empty() { "-".to_owned() } else {
                        job.selector_fields.iter().map(|(field, count)| format!("{field} ({count})")).collect::<Vec<_>>().join(", ")
                    })
                } }
                @if let Some(drain) = &job.drain {
                    div { dt class="text-neutral-500" { "Drains" } dd { (drain.server_id) } }
                }
                div { dt class="text-neutral-500" { "Older apps" } dd { (match job.legacy.as_str() {
                    "rejoin" => "Reconnect them",
                    "wait" => "Wait for them to leave",
                    _ => "Leave their calls where they are",
                }) } }
                @if let Some(deadline) = &job.deadline_at {
                    div { dt class="text-neutral-500" { "Deadline" } dd { (deadline) } }
                }
                div { dt class="text-neutral-500" { "Started" } dd { (job.created_at) } }
                @if let Some(finished) = &job.finished_at {
                    div { dt class="text-neutral-500" { "Finished" } dd { (finished) } }
                }
            }
            @if can_control && !controls.is_empty() {
                form method="post" action=(post_action(config, "job_control")) class="mt-4 grid grid-cols-1 gap-3 sm:grid-cols-3 sm:items-end" {
                    (csrf_input(params.csrf_token))
                    input type="hidden" name="job_id" value=(job.job_id);
                    (select_field("control", "Action", &controls, controls[0].0))
                    (reason_field("job-control-reason"))
                    div { (submit_button("Apply")) }
                }
            }
        }))
        @if let Some(rooms) = &params.job_rooms {
            (card_with_header("Calls", html! {
                @if rooms.hidden_dm_rooms > 0 {
                    p class="mb-2 text-sm text-neutral-500" { (rooms.hidden_dm_rooms) " direct message calls are hidden from you." }
                }
                @if rooms.rooms.is_empty() {
                    p class="text-sm text-neutral-500" { "This job holds no calls." }
                } @else {
                    div class="table-scroll overflow-x-auto" {
                        table class="min-w-full divide-y divide-neutral-200" {
                            thead { tr {
                                th class=(TH_CLASS) { "Call" }
                                th class=(TH_CLASS) { "From" }
                                th class=(TH_CLASS) { "To" }
                                th class=(TH_CLASS) { "Step" }
                                th class=(TH_CLASS) { "Outcome" }
                                th class=(TH_CLASS) { "People moved" }
                            } }
                            tbody class="divide-y divide-neutral-100" {
                                @for room in &rooms.rooms {
                                    tr {
                                        td class=(TD_CLASS) { (room.room) }
                                        td class=(TD_CLASS) { (room.source) }
                                        td class=(TD_CLASS) { (room.target.as_deref().unwrap_or("-")) }
                                        td class=(TD_CLASS) { (room.step.replace('_', " ")) }
                                        td class=(TD_CLASS) {
                                            (room.outcome.as_deref().unwrap_or("-"))
                                            @if let Some(reason) = &room.abort_reason { br; span class="text-neutral-500" { (reason.replace('_', " ")) } }
                                        }
                                        td class=(TD_CLASS) {
                                            (room.moved)
                                            @if room.fell_back > 0 { ", " (room.fell_back) " fell back" }
                                            @if room.fresh_group { ", new encryption group" }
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

fn prefill<'a>(query: &'a VoiceOpsQuery, key: &str) -> &'a str {
    let value = match key {
        "nodes" => &query.nodes,
        "guilds" => &query.guilds,
        "channels" => &query.channels,
        "dm_calls" => &query.dm_calls,
        "users" => &query.users,
        "rooms" => &query.rooms,
        _ => &None,
    };
    value.as_deref().unwrap_or("")
}

fn move_tab(config: &AdminConfig, params: &VoiceOpsPageParams<'_>) -> Markup {
    let preview_url = format!("{}{OPS_PREVIEW_PATH}", config.base_path);
    html! {
        @if let Some(nodes) = &params.nodes { (fleet_notes(nodes)) }
        form method="post" action=(post_action(config, "start_move"))
            hx-post=(preview_url) hx-trigger="load, change delay:600ms" hx-target="#move-preview" hx-swap="innerHTML"
            data-admin-result-form="true" class="space-y-6" {
            (csrf_input(params.csrf_token))
            input type="hidden" name="action_id" value=(params.action_id);
            (card_with_header("What to move", html! {
                div class="grid grid-cols-1 gap-3 sm:grid-cols-3" {
                    (select_field("kind", "Job", &[("move", "Move"), ("rebalance", "Even out load"), ("collapse", "Gather onto one server")], "move"))
                    (select_field("granularity", "Move", &[("room", "Whole calls"), ("participants", "Only the people picked")], "room"))
                    @for (key, label) in SELECTOR_LISTS {
                        (text_field(key, label, prefill(params.query, key), "IDs, separated by commas"))
                    }
                    (text_field("min_class", "Lowest class", "", "0 to 4"))
                    (text_field("max_class", "Highest class", "", "0 to 4"))
                    (select_field("has_screen", "Screen share", &[("", "Any"), ("yes", "With a screen share"), ("no", "Without")], ""))
                    (select_field("has_video", "Camera", &[("", "Any"), ("yes", "With a camera"), ("no", "Without")], ""))
                    (select_field("client_mix", "Apps", &[("any", "Any"), ("seamless_only", "Only calls where everyone can move without reconnecting")], "any"))
                    (text_field("fraction", "Share of what matches (%)", "", "100"))
                    (text_field("max_rooms", "Most calls", "", "No limit"))
                    (text_field("max_participants", "Most people", "", "No limit"))
                    @for (key, label) in EXCLUDE_LISTS {
                        (text_field(&format!("exclude_{key}"), label, "", "IDs, separated by commas"))
                    }
                }
            }))
            (card_with_header("Where to", html! {
                div class="grid grid-cols-1 gap-3 sm:grid-cols-3" {
                    (select_field("target_kind", "Target", &[("auto", "Best servers"), ("nodes", "These servers"), ("pool", "A pool"), ("region", "A region")], "auto"))
                    (text_field("target_value", "Servers, pool or region", "", "fra-2, fra-3"))
                    div class="flex items-end" { (checkbox("allow_cross_region", "Allow other regions", false)) }
                    (select_field("legacy", "People on older apps", &[("", "Default for this job"), ("rejoin", "Reconnect them"), ("wait", "Wait for them to leave"), ("skip_room", "Leave their calls where they are")], ""))
                    (text_field("deadline_minutes", "Deadline in minutes", "", "None"))
                    (select_field("on_deadline", "At the deadline", &[("rejoin", "Reconnect who is left"), ("leave", "Disconnect who is left")], "rejoin"))
                    (text_field("max_moves", "Most calls to move when evening out", "", "50"))
                    (text_field("band_high", "Busy above (%)", "", "75"))
                    (text_field("band_low", "Quiet below (%)", "", "45"))
                    div class="flex items-end" { (checkbox("follow", "While this job runs, start new calls of what it picks where it moves calls", false)) }
                }
            }))
            (card_with_header("Preview", html! {
                div id="move-preview" aria-live="polite" {
                    p class="text-sm text-neutral-500" { "The plan appears here as you fill in the form." }
                }
            }))
            div class="grid grid-cols-1 gap-3 sm:grid-cols-3 sm:items-end" {
                (reason_field("move-reason"))
                div { (danger_button("Start the move")) }
            }
        }
    }
}

pub fn preview_fragment(preview: &Result<OpsJobResult, String>) -> Markup {
    match preview {
        Err(error) => html! { p class="text-sm text-red-700" role="alert" { (error) } },
        Ok(result) => match &result.plan {
            None => html! { p class="text-sm text-neutral-500" { "There is no plan to show." } },
            Some(plan) => plan_markup(plan),
        },
    }
}

fn people_count(count: i64) -> String {
    if count == 1 {
        "1 person".to_owned()
    } else {
        format!("{count} people")
    }
}

pub fn plan_summary(plan: &OpsPlan) -> String {
    let calls = plan.rooms.len();
    let calls_text = if calls == 1 {
        "1 call".to_owned()
    } else {
        format!("{calls} calls")
    };
    format!(
        "{calls_text} will move. {} will move without reconnecting and {} will reconnect. This takes {}.",
        people_count(plan.clients.seamless),
        people_count(plan.clients.legacy),
        duration_text(plan.expected_seconds)
    )
}

fn plan_markup(plan: &OpsPlan) -> Markup {
    html! {
        div class="space-y-3" {
            p class="text-sm text-neutral-900" { (plan_summary(plan)) }
            @if plan.hidden_dm_rooms > 0 {
                p class="text-sm text-neutral-500" { (plan.hidden_dm_rooms) " direct message calls are counted but hidden from you." }
            }
            @if !plan.warnings.is_empty() {
                ul class="list-disc space-y-1 pl-5 text-sm text-amber-900" {
                    @for warning in &plan.warnings { li { (warning.message) } }
                }
            }
            @if !plan.per_target.is_empty() {
                div class="table-scroll overflow-x-auto" {
                    table class="min-w-full divide-y divide-neutral-200" {
                        thead { tr {
                            th class=(TH_CLASS) { "Target" }
                            th class=(TH_CLASS) { "Calls" }
                            th class=(TH_CLASS) { "Sessions" }
                        } }
                        tbody class="divide-y divide-neutral-100" {
                            @for (server, load) in &plan.per_target {
                                tr {
                                    td class=(TD_CLASS) { (server) }
                                    td class=(TD_CLASS) { (load.rooms) }
                                    td class=(TD_CLASS) { (load.sessions) }
                                }
                            }
                        }
                    }
                }
            }
            @if !plan.rooms.is_empty() {
                details class="text-sm" {
                    summary class="cursor-pointer text-neutral-700" { "Calls in the plan" }
                    ul class="mt-2 space-y-1" {
                        @for room in &plan.rooms {
                            li {
                                (room.room) ": " (room.source) " to "
                                (room.targets.first().map_or("-", |target| target.server_id.as_str()))
                                @if room.cross_region { ", adds about " (room.added_delay_ms) " ms" }
                            }
                        }
                    }
                }
            }
            @if !plan.skipped.is_empty() {
                p class="text-sm text-neutral-500" { (plan.skipped.len()) " calls stay where they are." }
            }
        }
    }
}

fn pins_tab(config: &AdminConfig, acls: &[String], params: &VoiceOpsPageParams<'_>) -> Markup {
    let can_update = acl::has_permission(acls, acl::VOICE_OPS_PIN_UPDATE);
    html! {
        @if let Some(pins) = &params.pins {
            @if pins.hidden_dm_pins > 0 {
                p class="text-sm text-neutral-500" { (pins.hidden_dm_pins) " pins on direct message calls are hidden from you." }
            }
            @if pins.pins.is_empty() {
                p class="text-sm text-neutral-500" { "No placement pins." }
            } @else {
                div class="table-scroll overflow-x-auto" {
                    table class="min-w-full divide-y divide-neutral-200" {
                        thead { tr {
                            th class=(TH_CLASS) { "For" }
                            th class=(TH_CLASS) { "Keeps calls on" }
                            th class=(TH_CLASS) { "How" }
                            th class=(TH_CLASS) { "Ends" }
                            th class=(TH_CLASS) { "Note" }
                            @if can_update { th class=(TH_CLASS) { "Change" } }
                        } }
                        tbody class="divide-y divide-neutral-100" {
                            @for pin in &pins.pins {
                                tr {
                                    td class=(TD_CLASS) { (subject_label(&pin.subject.kind)) " " (pin.subject.id) }
                                    td class=(TD_CLASS) { (target_label(&pin.target)) }
                                    td class=(TD_CLASS) { (if pin.mode == "require" { "Required" } else { "Preferred" }) @if !pin.active { ", ended" } }
                                    td class=(TD_CLASS) { (pin.expires_at.as_deref().unwrap_or("Never")) }
                                    td class=(TD_CLASS) { (pin.note.as_deref().unwrap_or("-")) }
                                    @if can_update {
                                        td class=(TD_CLASS) {
                                            form method="post" action=(post_action(config, "update_pin")) class="flex flex-col gap-2" {
                                                (csrf_input(params.csrf_token))
                                                input type="hidden" name="rule_id" value=(pin.rule_id);
                                                input type="hidden" name="version" value=(pin.version);
                                                (select_field("pin_mode", "Mode", &[("prefer", "Preferred"), ("require", "Required")], &pin.mode))
                                                (reason_field(&format!("pin-reason-{}", pin.rule_id)))
                                                (secondary_button("Save"))
                                            }
                                            form method="post" action=(post_action(config, "delete_pin")) class="mt-2 flex flex-col gap-2" {
                                                (csrf_input(params.csrf_token))
                                                input type="hidden" name="rule_id" value=(pin.rule_id);
                                                input type="hidden" name="version" value=(pin.version);
                                                (reason_field(&format!("pin-delete-reason-{}", pin.rule_id)))
                                                (danger_button("Delete"))
                                            }
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            }
            @if can_update {
                (card_with_header("New pin", html! {
                    form method="post" action=(post_action(config, "create_pin")) class="grid grid-cols-1 gap-3 sm:grid-cols-3 sm:items-end" {
                        (csrf_input(params.csrf_token))
                        (select_field("subject_kind", "For", &[("guild", "A community"), ("channel", "A channel"), ("dm_call", "A direct message call")], "guild"))
                        (text_field("subject_id", "ID", "", "123456789"))
                        (select_field("target_kind", "Keep its calls on", &[("region", "A region"), ("pool", "A pool"), ("nodes", "These servers")], "region"))
                        (text_field("target_value", "Region, pool or servers", "", "fra"))
                        (select_field("pin_mode", "How", &[("prefer", "Prefer it"), ("require", "Require it")], "prefer"))
                        (select_field("expires_in", "Ends", &std::iter::once(("", "Never")).chain(PIN_EXPIRY_CHOICES.iter().map(|(id, _)| (*id, *id))).collect::<Vec<_>>(), ""))
                        (text_field("note", "Note", "", "Why this pin exists"))
                        div class="flex items-end" { (checkbox("enforce_now", "Move live calls that break a required pin now", false)) }
                        (reason_field("pin-create-reason"))
                        div { (submit_button("Save pin")) }
                    }
                }))
            }
            (card_with_header("Placement weights", html! {
                form method="post" action=(post_action(config, "weights")) class="grid grid-cols-1 gap-3 sm:grid-cols-4 sm:items-end" {
                    (csrf_input(params.csrf_token))
                    @for (key, label) in WEIGHT_KEYS {
                        (text_field(key, label, &pins.weights.get(*key).map(i64::to_string).unwrap_or_default(), "Default"))
                    }
                    @if can_update {
                        (reason_field("weights-reason"))
                        div { (submit_button("Save weights")) }
                    }
                }
            }))
        }
    }
}

fn subject_label(kind: &str) -> &'static str {
    match kind {
        "guild" => "Community",
        "channel" => "Channel",
        "dm_call" => "Direct message call",
        _ => "Subject",
    }
}

fn target_label(target: &serde_json::Value) -> String {
    if let Some(nodes) = target.get("nodes").and_then(serde_json::Value::as_array) {
        let names: Vec<&str> = nodes.iter().filter_map(serde_json::Value::as_str).collect();
        return format!("Servers {}", names.join(", "));
    }
    if let Some(pool) = target.get("pool").and_then(serde_json::Value::as_str) {
        return format!("Pool {pool}");
    }
    if let Some(region) = target.get("region").and_then(serde_json::Value::as_str) {
        return format!("Region {region}");
    }
    "Best servers".to_owned()
}

fn canary_tab(config: &AdminConfig, acls: &[String], params: &VoiceOpsPageParams<'_>) -> Markup {
    let can_update = acl::has_permission(acls, acl::VOICE_OPS_CANARY_UPDATE);
    html! {
        @if let Some(canary) = &params.canary {
            (card_with_header("Current canary", html! {
                @match &canary.canary {
                    Some(running) => {
                        dl class="grid grid-cols-1 gap-x-6 gap-y-2 text-sm sm:grid-cols-2" {
                            div { dt class="text-neutral-500" { "Build" } dd { (running.build) } }
                            div { dt class="text-neutral-500" { "Servers" } dd { (running.nodes.join(", ")) } }
                            div { dt class="text-neutral-500" { "Share of new calls" } dd { (running.weight_percent) " %" } }
                            div { dt class="text-neutral-500" { "Fills live calls" } dd { (if running.fill_rooms { "Yes" } else { "No" }) } }
                            div { dt class="text-neutral-500" { "Stops when" } dd {
                                (percent_text(running.guard.fell_back_permille as f64 / 10.0)) " of moves fall back, or "
                                (percent_text(running.guard.failure_permille as f64 / 10.0)) " of calls fail"
                            } }
                            div { dt class="text-neutral-500" { "Started by" } dd { (canary.by.as_deref().unwrap_or("-")) } }
                        }
                        @if can_update {
                            div class="mt-4 grid grid-cols-1 gap-3 sm:grid-cols-2" {
                                form method="post" action=(post_action(config, "promote_canary")) class="flex flex-col gap-2" {
                                    (csrf_input(params.csrf_token))
                                    (reason_field("canary-promote-reason"))
                                    (submit_button("Promote"))
                                }
                                form method="post" action=(post_action(config, "abort_canary")) class="flex flex-col gap-2" {
                                    (csrf_input(params.csrf_token))
                                    (reason_field("canary-abort-reason"))
                                    (danger_button("Abort and drain its servers"))
                                }
                            }
                        }
                    }
                    None => {
                        p class="text-sm text-neutral-500" {
                            @match canary.state.as_str() {
                                "promoted" => { "No canary is running. The last one was promoted." }
                                "aborted" => {
                                    "No canary is running. The last one was stopped"
                                    @if let Some(cause) = &canary.cause { " by its guard (" (cause) ")" }
                                    "."
                                }
                                _ => { "No canary is running." }
                            }
                        }
                    }
                }
            }))
            @if can_update {
                (card_with_header("Start or change the canary", html! {
                    form method="post" action=(post_action(config, "set_canary")) class="grid grid-cols-1 gap-3 sm:grid-cols-3 sm:items-end" {
                        (csrf_input(params.csrf_token))
                        (text_field("build", "Build", canary.canary.as_ref().map_or("", |c| c.build.as_str()), "voice-2026.11.27"))
                        (text_field("canary_nodes", "Servers", &canary.canary.as_ref().map(|c| c.nodes.join(", ")).unwrap_or_default(), "fra-2"))
                        (text_field("weight_percent", "Share of new calls (%)", &canary.canary.as_ref().map(|c| c.weight_percent.to_string()).unwrap_or_default(), "5"))
                        (text_field("fell_back_percent", "Stop when this share of moves fall back (%)", "", "5"))
                        (text_field("failure_percent", "Stop when this share of calls fail (%)", "", "10"))
                        div class="flex items-end" { (checkbox("fill_rooms", "Also move that share of live calls onto it", false)) }
                        (reason_field("canary-reason"))
                        div { (submit_button("Save canary")) }
                    }
                }))
            }
        }
    }
}

fn autobalance_tab(
    config: &AdminConfig,
    acls: &[String],
    params: &VoiceOpsPageParams<'_>,
) -> Markup {
    let can_update = acl::has_permission(acls, acl::VOICE_OPS_AUTOBALANCE_UPDATE);
    html! {
        @if let Some(policy) = &params.autobalance {
            @let current = policy.autobalance.as_ref();
            (card_with_header("Automatic balance", html! {
                p class="text-sm text-neutral-700" {
                    @match current {
                        Some(on) if on.enabled => {
                            "On. Every " ((on.interval_s + 30) / 60) " minutes one server plans a rebalance and moves calls only when servers are out of balance."
                        }
                        _ => { "Off. Servers are only evened out when someone starts a job." }
                    }
                }
                @if let Some(job_id) = &policy.last_job_id {
                    p class="text-sm text-neutral-500" {
                        "Last job: "
                        a class=(LINK_CLASS) href=(url(&config.base_path, &[("tab", "jobs"), ("job_id", job_id)])) { (job_id) }
                    }
                }
                @if let Some(by) = &policy.by {
                    p class="text-sm text-neutral-500" { "Version " (policy.version) ", saved by " (by) }
                }
                @if can_update {
                    form method="post" action=(post_action(config, "autobalance")) class="mt-4 grid grid-cols-1 gap-3 sm:grid-cols-3 sm:items-end" {
                        (csrf_input(params.csrf_token))
                        div class="flex items-end" { (checkbox("enabled", "Turn it on", current.is_some_and(|c| c.enabled))) }
                        (text_field("interval_minutes", "Every this many minutes", &current.map(|c| (c.interval_s / 60).to_string()).unwrap_or_default(), "10"))
                        (text_field("max_moves", "Most calls each time", &current.and_then(|c| c.max_moves).map(|m| m.to_string()).unwrap_or_default(), "50"))
                        (text_field("band_high", "Busy above (%)", "", "75"))
                        (text_field("band_low", "Quiet below (%)", "", "45"))
                        (text_field("band_spread", "Spread from the average (%)", "", "15"))
                        (text_field("scope_regions", "Only these regions", "", "All"))
                        (text_field("scope_pools", "Only these pools", "", "All"))
                        (reason_field("autobalance-reason"))
                        div { (submit_button("Save")) }
                    }
                }
            }))
            (card_with_header("Pace limits", html! {
                p class="mb-3 text-sm text-neutral-500" { "Every job's pace is held under these." }
                form method="post" action=(post_action(config, "pace_limits")) class="grid grid-cols-1 gap-3 sm:grid-cols-4 sm:items-end" {
                    (csrf_input(params.csrf_token))
                    @for (key, label) in PACE_KEYS {
                        (text_field(key, label, &policy.pace_limits.get(*key).map(i64::to_string).unwrap_or_default(), "Maximum"))
                    }
                    @if acl::has_permission(acls, acl::VOICE_OPS_AUTOBALANCE_UPDATE) {
                        (reason_field("pace-reason"))
                        div { (submit_button("Save pace limits")) }
                    }
                }
            }))
        }
    }
}
