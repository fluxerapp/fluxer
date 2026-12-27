// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::{
    acl,
    admin_flags::{
        COPYRIGHT_REASON_CODE, ENFORCEMENT_REASONS, EnforcementHandling, deletion_reason_label,
        enforcement_reason,
    },
    api::{generated::types::EnforcementKindType, types::ReportEntry},
    templates::components::{
        alert::{AlertVariant, alert},
        enforcement_fields::{
            FIELD_HELP_CLASS, FIELD_INPUT_CLASS, FIELD_LABEL_CLASS, INTERNAL_NOTE_MAX_CHARS,
            can_take_action, enforcement_closure_days, required_mark, take_action_href,
        },
        form::{Checkbox, csrf_input, danger_button, opt_out_checkbox, submit_button},
        message_data::ordered_messages,
        report_category::report_category_label,
        section_card::section_card,
        support::{SupportOrigin, can_offer_support, support_href},
    },
    utils::plural::count_noun,
};
use maud::{Markup, html};

const FICTIONAL_MINOR_REASON_CODE: i32 = 35;
const VIOLENT_EXTREMISM_REASON_CODE: i32 = 24;
const SPAM_CLOSURE_CODES: &[i32] = &[3, 8, 21];
const SUPPORT_CODE: i32 = 25;
const MAX_EVIDENCE: usize = 50;
const PREVIEW_CHARS: usize = 160;
const DEFAULT_SUSPENSION_HOURS: &str = "72";
const SUSPENSION_DURATIONS: &[(&str, &str)] = &[
    ("1", "1 hour"),
    ("12", "12 hours"),
    ("24", "1 day"),
    ("72", "3 days"),
    ("120", "5 days"),
    ("168", "1 week"),
    ("336", "2 weeks"),
    ("720", "30 days"),
];
const NOT_ENOUGH_EVIDENCE_COMMENT: &str =
    "We looked into your report but could not find enough to act on.";

pub enum QuickSubject<'a> {
    User { id: &'a str, bot: bool },
    Guild(&'a str),
    Other,
}

pub enum ResolveTarget<'a> {
    Report {
        report_id: &'a str,
        in_queue: bool,
    },
    Group {
        back: &'a str,
        loaded_at: i64,
        in_queue: bool,
    },
}

pub struct QuickActions<'a> {
    pub base: &'a str,
    pub acls: &'a [String],
    pub csrf_token: &'a str,
    pub open: &'a [&'a ReportEntry],
    pub contexts: &'a [&'a ReportEntry],
    pub subject: QuickSubject<'a>,
    pub resolve: ResolveTarget<'a>,
    pub refresh_target: &'a str,
    pub self_hosted: bool,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Careful {
    ChildSafety,
    ViolentExtremism,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Action {
    RemoveMessages,
    Warn,
    Suspend,
    Ban,
    SpamClosure,
    RemoveCommunity,
    OfferSupport,
    NoViolation,
    NotEnoughEvidence,
    Duplicate,
}

impl Action {
    fn key(self) -> &'static str {
        match self {
            Self::RemoveMessages => "remove",
            Self::Warn => "warn",
            Self::Suspend => "suspend",
            Self::Ban => "ban",
            Self::SpamClosure => "spam_closure",
            Self::RemoveCommunity => "remove_community",
            Self::OfferSupport => "offer_support",
            Self::NoViolation => "no_violation",
            Self::NotEnoughEvidence => "not_enough_evidence",
            Self::Duplicate => "duplicate",
        }
    }

    fn kind(self) -> Option<EnforcementKindType> {
        match self {
            Self::RemoveMessages => Some(EnforcementKindType::ContentRemoval),
            Self::Warn => Some(EnforcementKindType::Warning),
            Self::Suspend | Self::Ban => Some(EnforcementKindType::Suspension),
            Self::SpamClosure => Some(EnforcementKindType::Closure),
            Self::RemoveCommunity => Some(EnforcementKindType::CommunityRemoval),
            Self::OfferSupport | Self::NoViolation | Self::NotEnoughEvidence | Self::Duplicate => {
                None
            }
        }
    }
}

fn reason_key_code(reason: &str) -> Option<i32> {
    Some(match reason {
        "spam" | "fake_account" => 3,
        "platform_abuse" => 6,
        "raid" | "metric_manipulation" => 5,
        "fraud" | "account_trading" => 8,
        "harassment" | "unwanted_contact" | "false_claims_about_person" => 11,
        "hate_slurs" | "hate_dehumanizing" | "hate_incitement" | "atrocity_denial"
        | "lgbtq_targeting" | "conversion_therapy" | "hate_other" => 20,
        "violent_threat" | "violence_incitement" => 23,
        "violence_glorification" | "graphic_violence" => 16,
        "terrorism_extremism" => VIOLENT_EXTREMISM_REASON_CODE,
        "harmful_false_claims" | "deceptive_synthetic_media" => 28,
        "sexual_unwanted" => 15,
        "adult_content_unmarked" => 26,
        "intimate_image_abuse" => 7,
        "sexual_exploitation" | "illegal_goods" | "illegal_activity" => 27,
        "doxxing" => 10,
        "self_harm_promotion"
        | "suicide_promotion"
        | "eating_disorder_promotion"
        | "self_harm_graphic"
        | "self_harm_pressure" => SUPPORT_CODE,
        "impersonation_staff"
        | "impersonation_person"
        | "impersonation_public_figure"
        | "impersonation_organization" => 22,
        "malware_phishing" => 21,
        "ban_evasion" => 17,
        "copyright" => COPYRIGHT_REASON_CODE,
        "minor_fictional_sexualization" => FICTIONAL_MINOR_REASON_CODE,
        "csam" => 9,
        _ => return None,
    })
}

fn category_code(category: &str) -> Option<i32> {
    Some(match category {
        "harassment" => 11,
        "hate_speech" => 20,
        "spam" | "spam_account" => 3,
        "illegal_activity" => 27,
        "impersonation" => 22,
        "violent_content" => 16,
        "nsfw_violation" => 26,
        "doxxing" => 10,
        "malicious_links" | "malware_distribution" => 21,
        "raid_coordination" => 5,
        "self_harm" => SUPPORT_CODE,
        "extremist_community" => VIOLENT_EXTREMISM_REASON_CODE,
        "child_safety" => 13,
        _ => return None,
    })
}

pub fn reason_code(report: &ReportEntry) -> Option<i32> {
    match report.reason.as_deref() {
        Some(reason) => reason_key_code(reason),
        None => report.category.as_deref().and_then(category_code),
    }
}

pub fn careful(report: &ReportEntry) -> Option<Careful> {
    let code = reason_code(report);
    let child_reason = report.reason.as_deref().is_some_and(|reason| {
        reason.starts_with("minor_") || matches!(reason, "csam" | "underage")
    });
    let child_category = matches!(
        report.category.as_deref(),
        Some("child_safety" | "underage_user")
    );
    if child_reason || child_category || matches!(code, Some(9 | 13 | FICTIONAL_MINOR_REASON_CODE))
    {
        return Some(Careful::ChildSafety);
    }
    let restricted = code
        .and_then(enforcement_reason)
        .is_some_and(|reason| reason.handling == EnforcementHandling::Restricted);
    (restricted || code == Some(VIOLENT_EXTREMISM_REASON_CODE)).then_some(Careful::ViolentExtremism)
}

fn wants_support(report: &ReportEntry) -> bool {
    report.reason.as_deref() == Some("wellbeing_concern")
        || report.category.as_deref() == Some("self_harm")
        || reason_code(report) == Some(SUPPORT_CODE)
}

fn is_call_report(report: &ReportEntry) -> bool {
    report.report_type == 1
        && report.flow.as_ref().is_some_and(|flow| {
            flow.steps
                .iter()
                .any(|step| step.option_id.as_deref() == Some("call"))
        })
}

fn has(view: &QuickActions<'_>, permission: &str) -> bool {
    acl::has_permission(view.acls, permission)
}

struct EvidenceMessage {
    channel_id: String,
    message_id: String,
    preview: String,
    attachments: usize,
    reported: bool,
}

impl EvidenceMessage {
    fn reference(&self) -> String {
        format!("{}/{}", self.channel_id, self.message_id)
    }
}

fn preview_text(content: &str) -> String {
    let trimmed = content.trim();
    match trimmed.char_indices().nth(PREVIEW_CHARS) {
        Some((end, _)) => format!("{}...", &trimmed[..end]),
        None => trimmed.to_owned(),
    }
}

fn evidence_messages(subject_id: &str, view: &QuickActions<'_>) -> Vec<EvidenceMessage> {
    let mut found: Vec<EvidenceMessage> = Vec::new();
    let reported_ids = view
        .open
        .iter()
        .filter(|report| report.reported_user_id.as_deref() == Some(subject_id))
        .filter_map(|report| report.reported_message_id.as_deref())
        .collect::<Vec<_>>();
    for report in view.contexts {
        let Some(values) = report.message_context.as_deref() else {
            continue;
        };
        for message in ordered_messages(values) {
            if message.author_id != subject_id
                || message.channel_id.is_empty()
                || found.iter().any(|known| known.message_id == message.id)
            {
                continue;
            }
            found.push(EvidenceMessage {
                reported: reported_ids.contains(&message.id.as_str()),
                preview: preview_text(&message.content),
                attachments: message.attachments.len() + message.missing_attachments.len(),
                channel_id: message.channel_id,
                message_id: message.id,
            });
        }
    }
    for report in view.open {
        if let (Some(channel_id), Some(message_id), true) = (
            report.reported_channel_id.as_deref(),
            report.reported_message_id.as_deref(),
            report.reported_user_id.as_deref() == Some(subject_id),
        ) && !found.iter().any(|known| known.message_id == message_id)
        {
            found.push(EvidenceMessage {
                channel_id: channel_id.to_owned(),
                message_id: message_id.to_owned(),
                preview: String::new(),
                attachments: 0,
                reported: true,
            });
        }
    }
    found.sort_by_key(|message| !message.reported);
    found.truncate(MAX_EVIDENCE);
    found
}

fn reason_label(report: &ReportEntry) -> String {
    report
        .reason_label
        .clone()
        .or_else(|| report.reason.clone())
        .or_else(|| {
            report
                .category
                .as_deref()
                .map(|category| report_category_label(category).to_owned())
        })
        .unwrap_or_else(|| "Reported content".to_owned())
}

fn place(report: &ReportEntry) -> String {
    match report.report_type {
        0 => match report.reported_channel_name.as_deref() {
            Some(name) => format!("in #{name}"),
            None => "in a direct message".to_owned(),
        },
        1 if is_call_report(report) => "in a call".to_owned(),
        1 => "on the profile".to_owned(),
        2 => "in the community".to_owned(),
        _ => String::new(),
    }
}

fn report_list(ids: &[&str]) -> String {
    match ids {
        [] => String::new(),
        [one] => format!("report {one}"),
        [first, second] => format!("reports {first} and {second}"),
        [first, second, third] => format!("reports {first}, {second} and {third}"),
        [first, second, rest @ ..] => format!("reports {first}, {second} and {} more", rest.len()),
    }
}

fn note_template(open: &[&ReportEntry]) -> String {
    let Some(first) = open.first() else {
        return String::new();
    };
    let ids = open
        .iter()
        .map(|report| report.report_id.as_str())
        .collect::<Vec<_>>();
    let place = place(first);
    let note = if place.is_empty() {
        format!("{} ({})", reason_label(first), report_list(&ids))
    } else {
        format!("{} {place} ({})", reason_label(first), report_list(&ids))
    };
    note.chars().take(INTERNAL_NOTE_MAX_CHARS).collect()
}

fn group_code(open: &[&ReportEntry]) -> (Option<i32>, bool) {
    let mut codes = open
        .iter()
        .filter_map(|report| reason_code(report))
        .collect::<Vec<_>>();
    let first = codes.first().copied();
    codes.sort_unstable();
    codes.dedup();
    (first, codes.len() > 1)
}

fn quick_reason_allowed(code: i32, kind: EnforcementKindType) -> bool {
    code != COPYRIGHT_REASON_CODE
        && code != FICTIONAL_MINOR_REASON_CODE
        && enforcement_reason(code).is_some_and(|reason| {
            reason.handling != EnforcementHandling::Restricted && reason.allows(kind)
        })
}

fn enforcement_actions(
    view: &QuickActions<'_>,
    code: Option<i32>,
    has_messages: bool,
) -> Vec<Action> {
    let Some(code) = code else {
        return Vec::new();
    };
    let allowed = |action: Action| {
        action
            .kind()
            .is_some_and(|kind| quick_reason_allowed(code, kind))
    };
    let mut actions = Vec::new();
    match view.subject {
        QuickSubject::User { bot, .. } => {
            let spam = SPAM_CLOSURE_CODES.contains(&code);
            if spam && has(view, acl::USER_DELETE) {
                actions.push(Action::SpamClosure);
            }
            if !bot && has_messages && has(view, acl::MESSAGE_SHRED) {
                actions.push(Action::RemoveMessages);
            }
            if !bot && has(view, acl::USER_UPDATE_FLAGS) {
                actions.push(Action::Warn);
            }
            if has(view, acl::USER_TEMP_BAN) {
                actions.push(Action::Suspend);
                actions.push(Action::Ban);
            }
        }
        QuickSubject::Guild(_) => {
            if has(view, acl::GUILD_DELETE) {
                actions.push(Action::RemoveCommunity);
            }
        }
        QuickSubject::Other => {}
    }
    actions.retain(|action| allowed(*action));
    actions
}

fn resolution_actions(view: &QuickActions<'_>, support: bool) -> Vec<Action> {
    let mut actions = Vec::new();
    if support {
        actions.push(Action::OfferSupport);
    }
    if has(view, acl::REPORT_RESOLVE) {
        actions.push(Action::NoViolation);
        actions.push(Action::NotEnoughEvidence);
        actions.push(Action::Duplicate);
    }
    actions
}

fn primary_action(
    actions: &[Action],
    support: bool,
    call: bool,
    has_messages: bool,
) -> Option<Action> {
    let preferred: &[Action] = if support {
        &[Action::OfferSupport]
    } else if call && !has_messages {
        &[Action::NotEnoughEvidence]
    } else {
        &[
            Action::SpamClosure,
            Action::RemoveMessages,
            Action::Warn,
            Action::RemoveCommunity,
        ]
    };
    preferred
        .iter()
        .copied()
        .find(|action| actions.contains(action))
}

struct Prepared<'a> {
    code: Option<i32>,
    mixed: bool,
    evidence: Vec<EvidenceMessage>,
    note: String,
    report_ids: Vec<&'a str>,
    support_report: Option<&'a ReportEntry>,
    call: bool,
}

fn prepare<'a>(view: &QuickActions<'a>) -> Prepared<'a> {
    let (code, mixed) = group_code(view.open);
    let evidence = match view.subject {
        QuickSubject::User { id, .. } => evidence_messages(id, view),
        _ => Vec::new(),
    };
    let support_report = match view.subject {
        QuickSubject::User { .. } if can_offer_support(view.acls) => view
            .open
            .iter()
            .copied()
            .find(|report| wants_support(report)),
        _ => None,
    };
    Prepared {
        code,
        mixed,
        evidence,
        note: note_template(view.open),
        report_ids: view
            .open
            .iter()
            .map(|report| report.report_id.as_str())
            .collect(),
        support_report,
        call: view.open.iter().any(|report| is_call_report(report)),
    }
}

fn more_options_href(view: &QuickActions<'_>, prepared: &Prepared<'_>) -> Option<String> {
    let first = view.open.first()?;
    match view.subject {
        QuickSubject::User { id, .. } if can_take_action(view.acls) => {
            let ids = prepared.report_ids.join(",");
            let message = first
                .reported_channel_id
                .as_deref()
                .zip(first.reported_message_id.as_deref())
                .filter(|_| prepared.report_ids.len() == 1);
            Some(take_action_href(view.base, id, Some(&ids), message))
        }
        QuickSubject::Guild(id) => Some(format!("{}/guilds/{id}?tab=moderation", view.base)),
        _ => None,
    }
}

pub fn quick_actions_card(view: &QuickActions<'_>) -> Markup {
    if view.open.is_empty() {
        return html! {};
    }
    let prepared = prepare(view);
    let more = more_options_href(view, &prepared);
    let careful = view.open.iter().find_map(|report| careful(report));
    html! {
        div data-report-quick-actions=(careful.map_or("ready", |careful| match careful {
            Careful::ChildSafety => "child_safety",
            Careful::ViolentExtremism => "violent_extremism",
        })) {
            (section_card(
                Some("Quick actions"),
                Some("Filled in from the report. Each one opens a short review before anything is sent."),
                None,
                match careful {
                    Some(careful) => careful_body(careful, more.as_deref()),
                    None => actions_body(view, &prepared, more.as_deref()),
                },
            ))
        }
    }
}

fn careful_body(careful: Careful, more: Option<&str>) -> Markup {
    let (title, text) = match careful {
        Careful::ChildSafety => (
            "Child safety report",
            "There are no quick actions for child safety. Use the full forms, which ask for the required confirmations. Don't open media unless you have to.",
        ),
        Careful::ViolentExtremism => (
            "Violent extremism report",
            "There are no quick actions for violent extremism. Use the full forms, which ask for the required confirmations.",
        ),
    };
    html! {
        div class="flex flex-col gap-3" {
            (alert(AlertVariant::Warning, Some(title), html! {
                p class="text-sm" { (text) }
            }))
            @if let Some(href) = more {
                (more_link(href, "Open the full forms"))
            }
        }
    }
}

fn more_link(href: &str, label: &str) -> Markup {
    html! {
        a href=(href) data-quick-more=""
            class="label block rounded-lg border border-neutral-300 bg-white px-3 py-2 \
                   text-center text-neutral-700 text-sm transition-colors hover:bg-neutral-50" {
            (label)
        }
    }
}

fn actions_body(view: &QuickActions<'_>, prepared: &Prepared<'_>, more: Option<&str>) -> Markup {
    let has_messages = !prepared.evidence.is_empty();
    let mut actions = enforcement_actions(view, prepared.code, has_messages);
    actions.extend(resolution_actions(view, prepared.support_report.is_some()));
    let primary = primary_action(
        &actions,
        prepared.support_report.is_some(),
        prepared.call,
        has_messages,
    );
    if let Some(primary) = primary {
        actions.retain(|action| *action != primary);
        actions.insert(0, primary);
    }
    html! {
        div class="flex flex-col gap-3" {
            @if let Some(code) = prepared.code {
                p class="text-neutral-600 text-sm" data-quick-reason=(code) {
                    "Matched reason: " span class="font-medium text-neutral-900" { (deletion_reason_label(code)) }
                    @if prepared.mixed { ". These reports give different reasons, so check it." }
                }
            } @else {
                p class="text-neutral-600 text-sm" data-quick-reason="" {
                    @if prepared.support_report.is_some() {
                        "This reason doesn't break a rule by itself. Offer support if they may be at risk."
                    } @else {
                        "This reason has no matching rule. Use More options to act on it."
                    }
                }
            }
            @if prepared.call && !has_messages {
                p class="rounded-lg bg-amber-50 px-3 py-2 text-amber-800 text-sm" data-quick-call="" {
                    "Call report. Nothing from the call is stored, so there are no messages to attach."
                }
            }
            div class="flex flex-col gap-2" {
                @for action in &actions {
                    (action_entry(view, prepared, *action, Some(*action) == primary))
                }
            }
            @if let Some(href) = more {
                (more_link(href, "More options"))
            }
        }
    }
}

fn summary_label(action: Action, has_messages: bool) -> (&'static str, &'static str) {
    match action {
        Action::RemoveMessages => ("Remove messages", "Tells the user why"),
        Action::Warn => ("Warn", "Messages stay up"),
        Action::Suspend if has_messages => ("Remove + Suspend", "Pick how long"),
        Action::Suspend => ("Suspend", "Pick how long"),
        Action::Ban if has_messages => ("Remove + Ban", "Permanent suspension"),
        Action::Ban => ("Ban", "Permanent suspension"),
        Action::SpamClosure => ("Spam closure", "Closes the account"),
        Action::RemoveCommunity => ("Remove community", "Can't be undone"),
        Action::OfferSupport => ("Offer support", "Check, then send and close"),
        Action::NoViolation => ("No violation", "Resolves without action"),
        Action::NotEnoughEvidence => ("Not enough evidence", "Resolves as no violation"),
        Action::Duplicate => ("Duplicate of...", "Points to another report"),
    }
}

fn action_entry(
    view: &QuickActions<'_>,
    prepared: &Prepared<'_>,
    action: Action,
    primary: bool,
) -> Markup {
    let (label, hint) = summary_label(action, !prepared.evidence.is_empty());
    let summary_class = if primary {
        "flex cursor-pointer list-none items-center justify-between gap-3 rounded-lg bg-neutral-900 px-3 py-2 text-sm text-white [&::-webkit-details-marker]:hidden"
    } else {
        "flex cursor-pointer list-none items-center justify-between gap-3 rounded-lg px-3 py-2 text-sm text-neutral-800 hover:bg-neutral-50 [&::-webkit-details-marker]:hidden"
    };
    let hint_class = if primary {
        "text-neutral-300 text-xs"
    } else {
        "text-neutral-500 text-xs"
    };
    if action == Action::OfferSupport
        && let Some(report) = prepared.support_report
        && let QuickSubject::User { id, .. } = view.subject
    {
        let href = support_href(
            view.base,
            &SupportOrigin {
                user_id: id,
                report_id: Some(&report.report_id),
                message: report
                    .reported_channel_id
                    .as_deref()
                    .zip(report.reported_message_id.as_deref()),
            },
        );
        return html! {
            a href=(href) data-quick-action=(action.key())
                class={"rounded-lg border border-neutral-300 " (summary_class)} {
                span class="font-medium" { (label) }
                span class=(hint_class) { (hint) }
            }
        };
    }
    html! {
        details name="report-quick-action" class="group rounded-lg border border-neutral-300 bg-white"
            data-quick-action=(action.key()) {
            summary class=(summary_class) {
                span class="font-medium" { (label) }
                span class=(hint_class) { (hint) }
            }
            div class="border-neutral-200 border-t p-3" {
                (action_panel(view, prepared, action))
            }
        }
    }
}

fn action_panel(view: &QuickActions<'_>, prepared: &Prepared<'_>, action: Action) -> Markup {
    match action {
        Action::NoViolation => resolve_panel(
            view,
            prepared,
            ResolvePanel {
                resolution: "no_violation",
                summary: "The reporter is told we found no violation.",
                comment: "",
                duplicate: false,
                submit: "Resolve as no violation",
            },
        ),
        Action::NotEnoughEvidence => resolve_panel(
            view,
            prepared,
            ResolvePanel {
                resolution: "no_violation",
                summary: "Resolves as no violation. The comment tells the reporter we could not confirm it.",
                comment: NOT_ENOUGH_EVIDENCE_COMMENT,
                duplicate: false,
                submit: "Resolve as not enough evidence",
            },
        ),
        Action::Duplicate => resolve_panel(
            view,
            prepared,
            ResolvePanel {
                resolution: "duplicate",
                summary: "The reporter is told the outcome of the other report, or nothing while it is still open.",
                comment: "",
                duplicate: true,
                submit: "Resolve as duplicate",
            },
        ),
        Action::OfferSupport => html! {},
        _ => decision_panel(view, prepared, action),
    }
}

fn action_url(view: &QuickActions<'_>, action: Action) -> Option<String> {
    let base = view.base;
    let (path, name) = match (action, &view.subject) {
        (Action::RemoveCommunity, QuickSubject::Guild(id)) => {
            return Some(format!(
                "{base}/guilds/{id}?action=delete_guild&tab=moderation"
            ));
        }
        (_, QuickSubject::User { id, .. }) => (
            format!("{base}/users/{id}"),
            match action {
                Action::RemoveMessages => "remove_messages",
                Action::Warn => "warn",
                Action::Suspend | Action::Ban => "suspend",
                Action::SpamClosure => "close",
                _ => return None,
            },
        ),
        _ => return None,
    };
    Some(format!("{path}?action={name}&tab=moderation"))
}

fn decision_panel(view: &QuickActions<'_>, prepared: &Prepared<'_>, action: Action) -> Markup {
    let (Some(kind), Some(url), Some(code)) =
        (action.kind(), action_url(view, action), prepared.code)
    else {
        return html! {};
    };
    let prefix = format!("quick-{}", action.key());
    let can_pick = action == Action::RemoveMessages || has(view, acl::MESSAGE_LOOKUP);
    let removes = matches!(action, Action::Suspend | Action::Ban | Action::SpamClosure)
        && has(view, acl::MESSAGE_SHRED)
        && !prepared.evidence.is_empty();
    let needs_statement = prepared.evidence.is_empty() || !can_pick;
    let basis = matches!(
        action,
        Action::RemoveMessages | Action::SpamClosure | Action::RemoveCommunity
    );
    let danger = matches!(
        action,
        Action::Ban | Action::SpamClosure | Action::RemoveCommunity
    );
    let submit = match action {
        Action::RemoveMessages => "Remove and notify".to_owned(),
        Action::Warn => "Send warning".to_owned(),
        Action::Suspend if removes => "Remove and suspend".to_owned(),
        Action::Suspend => "Suspend account".to_owned(),
        Action::Ban if removes => "Remove and ban".to_owned(),
        Action::Ban => "Ban account".to_owned(),
        Action::SpamClosure => "Close account".to_owned(),
        Action::RemoveCommunity => "Remove community".to_owned(),
        _ => String::new(),
    };
    let reports = count_noun(prepared.report_ids.len() as u64, "report", "reports");
    html! {
        form method="post" action=(url) class="flex flex-col gap-3"
            data-admin-refresh-on-success=(view.refresh_target) {
            (csrf_input(view.csrf_token))
            @if basis {
                input type="hidden" name="basis" value="enforcement";
            }
            input type="hidden" name="source" value="report";
            input type="hidden" name="automation" value="none";
            @for id in &prepared.report_ids {
                input type="hidden" name="report_ids" value=(id);
            }
            @if action == Action::Ban {
                input type="hidden" name="duration_hours" value="0";
            }
            @if action == Action::SpamClosure {
                input type="hidden" name="days_until_deletion" value=(enforcement_closure_days(view.self_hosted));
            }
            @if removes {
                input type="hidden" name="remove_evidence" value="true";
            }
            p class="text-neutral-700 text-sm" { (decision_summary(view, action, &reports, removes)) }
            @if action == Action::Suspend {
                div class="space-y-1" {
                    label for={(prefix) "-duration"} class=(FIELD_LABEL_CLASS) { "Duration" }
                    select id={(prefix) "-duration"} name="duration_hours" required class=(FIELD_INPUT_CLASS) {
                        @for &(value, label) in SUSPENSION_DURATIONS {
                            option value=(value) selected[value == DEFAULT_SUSPENSION_HOURS] { (label) }
                        }
                    }
                }
            }
            (reason_select(&prefix, kind, code))
            (evidence_list(&prefix, &prepared.evidence, can_pick, action, removes))
            div class="space-y-1" {
                label for={(prefix) "-statement"} class=(FIELD_LABEL_CLASS) {
                    "Note to the user"
                    @if needs_statement { (required_mark()) }
                }
                textarea id={(prefix) "-statement"} name="statement" rows="2" maxlength="500"
                    required[needs_statement] class=(FIELD_INPUT_CLASS) {}
                p class=(FIELD_HELP_CLASS) {
                    @if needs_statement {
                        "Required, because no message is attached. "
                    }
                    "Shown to the user. Never name or describe other people."
                }
            }
            div class="space-y-1" {
                label for={(prefix) "-internal-note"} class=(FIELD_LABEL_CLASS) { "Internal note" (required_mark()) }
                input type="text" id={(prefix) "-internal-note"} name="internal_note" required
                    maxlength=(INTERNAL_NOTE_MAX_CHARS) value=(prepared.note) class=(FIELD_INPUT_CLASS);
                p class=(FIELD_HELP_CLASS) { "Staff only. Saved as the first note on the decision." }
            }
            div {
                @if danger { (danger_button(&submit)) } @else { (submit_button(&submit)) }
            }
        }
    }
}

fn decision_summary(
    view: &QuickActions<'_>,
    action: Action,
    reports: &str,
    removes: bool,
) -> String {
    let removal = if removes {
        " The messages below are saved as evidence, then removed."
    } else {
        ""
    };
    match action {
        Action::RemoveMessages => format!(
            "Removes the reported messages and the ticked ones after saving them as evidence. The user is told why. Resolves {reports}."
        ),
        Action::Warn => format!(
            "Sends a warning with these messages as evidence. Nothing is removed. Resolves {reports}."
        ),
        Action::Suspend => format!("Suspends the account. Resolves {reports}.{removal}"),
        Action::Ban => format!("Suspends the account permanently. Resolves {reports}.{removal}"),
        Action::SpamClosure => format!(
            "Closes the account. It is deleted in {} days. Resolves {reports}.{removal}",
            enforcement_closure_days(view.self_hosted)
        ),
        Action::RemoveCommunity => format!(
            "Removes the community with its channels, messages and settings. It can't be undone. Resolves {reports}."
        ),
        _ => String::new(),
    }
}

fn reason_select(prefix: &str, kind: EnforcementKindType, selected: i32) -> Markup {
    let id = format!("{prefix}-reason");
    html! {
        div class="space-y-1" {
            label for=(id) class=(FIELD_LABEL_CLASS) { "Reason" (required_mark()) }
            select id=(id) name="reason_code" required class=(FIELD_INPUT_CLASS) {
                @for reason in ENFORCEMENT_REASONS.iter().filter(|reason| quick_reason_allowed(reason.code, kind)) {
                    option value=(reason.code) selected[reason.code == selected] {
                        (deletion_reason_label(reason.code))
                    }
                }
            }
        }
    }
}

fn evidence_list(
    prefix: &str,
    evidence: &[EvidenceMessage],
    can_pick: bool,
    action: Action,
    removes: bool,
) -> Markup {
    if evidence.is_empty() {
        return html! {
            p class=(FIELD_HELP_CLASS) data-quick-evidence="none" { "No messages to attach." }
        };
    }
    let legend = match action {
        Action::RemoveMessages => "Messages to remove",
        _ if removes => "Evidence, removed after it is saved",
        _ => "Evidence",
    };
    html! {
        fieldset class="space-y-2" data-quick-evidence=(evidence.len()) {
            legend class=(FIELD_LABEL_CLASS) { (legend) }
            ul class="max-h-64 space-y-2 overflow-y-auto" {
                @for (index, message) in evidence.iter().enumerate() {
                    li class="rounded-md border border-neutral-200 bg-neutral-50 p-2" id={(prefix) "-evidence-" (index)} {
                        @if message.reported {
                            p class="font-medium text-neutral-900 text-sm" { "Reported message, always included" }
                        } @else if can_pick {
                            (Checkbox {
                                name: "evidence",
                                value: &message.reference(),
                                label: "Also by this user",
                                checked: true,
                                enabled: true,
                            }.render())
                        } @else {
                            p class="font-medium text-neutral-900 text-sm" { "Also by this user" }
                        }
                        @if !message.preview.is_empty() {
                            p class="mt-1 whitespace-pre-wrap break-words text-neutral-700 text-sm" { (message.preview) }
                        }
                        @if message.attachments > 0 {
                            p class="mt-1 text-neutral-500 text-xs" {
                                (count_noun(message.attachments as u64, "attachment", "attachments")) ", not shown here"
                            }
                        }
                        p class="mt-1 break-all font-mono text-neutral-400 text-xs" { (message.message_id) }
                    }
                }
            }
            @if !can_pick {
                p class=(FIELD_HELP_CLASS) { "You can't pick messages, so only the reported ones are attached." }
            }
        }
    }
}

struct ResolvePanel<'a> {
    resolution: &'a str,
    summary: &'a str,
    comment: &'a str,
    duplicate: bool,
    submit: &'a str,
}

fn resolve_panel(
    view: &QuickActions<'_>,
    prepared: &Prepared<'_>,
    panel: ResolvePanel<'_>,
) -> Markup {
    let prefix = format!(
        "quick-{}-{}",
        panel.resolution,
        if panel.comment.is_empty() {
            "plain"
        } else {
            "evidence"
        }
    );
    let (ids, duplicate_of) = match (panel.duplicate, &view.resolve) {
        (true, ResolveTarget::Group { .. }) if prepared.report_ids.len() > 1 => (
            prepared.report_ids[1..].to_vec(),
            prepared.report_ids.first().copied(),
        ),
        _ => (prepared.report_ids.clone(), None),
    };
    let count = count_noun(ids.len() as u64, "report", "reports");
    html! {
        @match &view.resolve {
            ResolveTarget::Report { report_id, in_queue } => {
                form method="post" action={(view.base) "/reports/" (report_id) "/resolve"} class="flex flex-col gap-3"
                    data-admin-refresh-on-success=(view.refresh_target) {
                    (csrf_input(view.csrf_token))
                    @if *in_queue { input type="hidden" name="queue" value="1"; }
                    (resolve_fields(&prefix, &panel, &count, duplicate_of))
                }
            }
            ResolveTarget::Group { back, loaded_at, in_queue } => {
                form method="post" action={(view.base) "/reports/group/resolve"} class="flex flex-col gap-3" {
                    (csrf_input(view.csrf_token))
                    input type="hidden" name="report_ids" value=(ids.join(","));
                    input type="hidden" name="back" value=(back);
                    input type="hidden" name="loaded_at" value=(loaded_at);
                    @if *in_queue { input type="hidden" name="queue" value="1"; }
                    (resolve_fields(&prefix, &panel, &count, duplicate_of))
                }
            }
        }
    }
}

fn resolve_fields(
    prefix: &str,
    panel: &ResolvePanel<'_>,
    count: &str,
    duplicate_of: Option<&str>,
) -> Markup {
    html! {
        input type="hidden" name="resolution" value=(panel.resolution);
        p class="text-neutral-700 text-sm" { "Resolves " (count) ". " (panel.summary) }
        @if panel.duplicate {
            div class="space-y-1" {
                label for={(prefix) "-duplicate-of"} class=(FIELD_LABEL_CLASS) { "Duplicate of" (required_mark()) }
                input type="text" id={(prefix) "-duplicate-of"} name="duplicate_of" required
                    value=[duplicate_of] placeholder="Report ID or link" class=(FIELD_INPUT_CLASS);
                p class=(FIELD_HELP_CLASS) {
                    @if duplicate_of.is_some() {
                        "Filled in with the oldest open report here, which stays open."
                    } @else {
                        "The report this one repeats, open or resolved."
                    }
                }
            }
        }
        div class="space-y-1" {
            label for={(prefix) "-comment"} class=(FIELD_LABEL_CLASS) { "Public comment to the reporter" }
            textarea id={(prefix) "-comment"} name="public_comment" rows="2" maxlength="512"
                class=(FIELD_INPUT_CLASS) { (panel.comment) }
        }
        (opt_out_checkbox("notify_reporter", "Include the public comment in the reporter notice"))
        div { (submit_button(panel.submit)) }
    }
}
