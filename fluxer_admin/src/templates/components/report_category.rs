// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::{
    api::types::ReportEntry,
    config::AdminConfig,
    templates::components::{
        badge::BadgeVariant,
        media::{guild_icon_url, initials},
    },
};

use maud::{Markup, html};

const REPORT_CATEGORIES: &[(&str, &str)] = &[
    ("harassment", "Harassment or bullying"),
    ("hate_speech", "Hate speech"),
    ("spam", "Spam"),
    ("illegal_activity", "Illegal activity"),
    ("impersonation", "Impersonation"),
    ("child_safety", "Child safety concerns"),
    ("other", "Other"),
    ("violent_content", "Violent or graphic content"),
    ("nsfw_violation", "NSFW policy violation"),
    ("doxxing", "Sharing personal information"),
    ("self_harm", "Self-harm or suicide"),
    ("malicious_links", "Malicious links"),
    ("spam_account", "Spam account"),
    ("underage_user", "Underage user"),
    ("inappropriate_profile", "Inappropriate profile"),
    ("raid_coordination", "Raid coordination"),
    ("malware_distribution", "Malware distribution"),
    ("extremist_community", "Extremist community"),
];

pub struct QueueSkipTopic {
    pub key: &'static str,
    pub label: &'static str,
    categories: &'static [&'static str],
    reasons: &'static [&'static str],
}

pub const QUEUE_SKIP_TOPICS: &[QueueSkipTopic] = &[
    QueueSkipTopic {
        key: "child_safety",
        label: "Child safety",
        categories: &["child_safety"],
        reasons: &[],
    },
    QueueSkipTopic {
        key: "violent_extremism",
        label: "Terrorism or violent extremism",
        categories: &["extremist_community"],
        reasons: &["terrorism_extremism"],
    },
    QueueSkipTopic {
        key: "graphic_violence",
        label: "Graphic or glorified violence",
        categories: &[],
        reasons: &["graphic_violence", "violence_glorification"],
    },
    QueueSkipTopic {
        key: "self_harm",
        label: "Self-harm or suicide",
        categories: &["self_harm"],
        reasons: &[],
    },
    QueueSkipTopic {
        key: "sexual_content",
        label: "Sexual content",
        categories: &["nsfw_violation"],
        reasons: &[
            "sexual_unwanted",
            "adult_content_unmarked",
            "intimate_image_abuse",
            "sexual_exploitation",
        ],
    },
];

pub fn report_queue_next_href(base: &str) -> String {
    format!("{base}/reports/queue/next")
}

pub fn report_queue_group_href(base: &str, target_key: &str) -> String {
    format!(
        "{base}/reports/group?target={}&queue=1",
        urlencoding::encode(target_key)
    )
}

pub fn report_queue_view_switch(
    base: &str,
    grouped: bool,
    flat_report: Option<&str>,
    target_key: &str,
) -> Markup {
    let flat_href = match flat_report {
        Some(report_id) => format!("{base}/reports/queue/view?view=flat&report={report_id}"),
        None => format!("{base}/reports/queue/view?view=flat"),
    };
    let grouped_href = format!(
        "{base}/reports/queue/view?view=grouped&target={}",
        urlencoding::encode(target_key)
    );
    let link = |current: bool, href: &str, label: &str| {
        html! {
            @if current {
                span class="font-medium text-neutral-900 text-sm" aria-current="page" { (label) }
            } @else {
                a href=(href) hx-boost="false" class="text-blue-600 text-sm hover:underline" { (label) }
            }
        }
    };
    html! {
        nav class="flex flex-col gap-1" aria-label="Queue view" data-report-queue-view=(if grouped { "grouped" } else { "flat" }) {
            (link(!grouped, &flat_href, "One report at a time"))
            (link(grouped, &grouped_href, "All reports for this user or community"))
        }
    }
}

pub fn report_target_key(report: &ReportEntry) -> String {
    let present = |value: &Option<String>| value.clone().filter(|value| !value.is_empty());
    if let Some(id) = present(&report.reported_user_id) {
        format!("user:{id}")
    } else if let Some(id) = present(&report.reported_webhook_id) {
        format!("webhook:{id}")
    } else if let Some(id) = present(&report.reported_guild_id).filter(|_| report.report_type == 2)
    {
        format!("guild:{id}")
    } else if let Some(id) = present(&report.reported_message_id) {
        format!("message:{id}")
    } else {
        format!("report:{}", report.report_id)
    }
}

pub const DEFAULT_QUEUE_SKIP_TOPICS: &[&str] = &["child_safety", "violent_extremism"];

impl QueueSkipTopic {
    fn matches(&self, report: &ReportEntry) -> bool {
        report
            .category
            .as_deref()
            .is_some_and(|category| self.categories.contains(&category))
            || report
                .reason
                .as_deref()
                .is_some_and(|reason| self.reasons.contains(&reason))
    }
}

pub fn queue_skips_report(skipped: &[String], report: &ReportEntry) -> bool {
    QUEUE_SKIP_TOPICS
        .iter()
        .filter(|topic| skipped.iter().any(|key| key == topic.key))
        .any(|topic| topic.matches(report))
}

pub fn report_category_label(category: &str) -> &str {
    REPORT_CATEGORIES
        .iter()
        .find_map(|(key, label)| (*key == category).then_some(*label))
        .unwrap_or(category)
}

pub fn reason_repeats_category(category: &str, reason_label: &str) -> bool {
    report_category_label(category).trim().to_lowercase() == reason_label.trim().to_lowercase()
}

pub fn report_category_options(selected: &str) -> Vec<(&str, &str)> {
    let mut options = std::iter::once(("", "All"))
        .chain(REPORT_CATEGORIES.iter().copied())
        .collect::<Vec<_>>();
    if !options.iter().any(|(key, _)| *key == selected) {
        options.push((selected, selected));
    }
    options
}

pub fn report_category(category: &str) -> Markup {
    html! {
        span data-report-category=(category) title=(category) {
            (report_category_label(category))
        }
    }
}

pub(crate) fn report_status(status: i32) -> (&'static str, BadgeVariant) {
    match status {
        0 => ("Pending", BadgeVariant::Warning),
        1 => ("Resolved", BadgeVariant::Success),
        _ => ("Unknown", BadgeVariant::Default),
    }
}

pub(crate) const ACTIONED_OUTCOMES: [&str; 4] = ["removed", "warned", "restricted", "action_taken"];

pub(crate) fn report_outcome_label(outcome: &str) -> Option<&'static str> {
    match outcome {
        "removed" => Some("Content removed"),
        "warned" => Some("Warning given"),
        "restricted" => Some("Account restricted"),
        "action_taken" => Some("Other action taken"),
        "no_violation" => Some("No violation"),
        "support_offered" => Some("Support offered"),
        _ => None,
    }
}

pub(crate) fn report_type(report_type: i32) -> (&'static str, BadgeVariant) {
    match report_type {
        0 => ("Message", BadgeVariant::Info),
        1 => ("User", BadgeVariant::Default),
        2 => ("Guild", BadgeVariant::Warning),
        _ => ("Unknown", BadgeVariant::Default),
    }
}

pub(crate) fn message_lookup_href(
    base: &str,
    channel_id: &str,
    message_id: Option<&str>,
) -> String {
    let mut href = format!(
        "{base}/messages?channel_id={}&context_limit=50",
        urlencoding::encode(channel_id)
    );
    if let Some(message_id) = message_id.filter(|id| !id.is_empty()) {
        href.push_str("&message_id=");
        href.push_str(&urlencoding::encode(message_id));
    }
    href
}

pub(crate) fn reported_guild_icon(
    config: &AdminConfig,
    report: &ReportEntry,
    guild_id: &str,
    label: &str,
) -> Markup {
    match guild_icon_url(
        config,
        guild_id,
        report.reported_guild_icon_hash.as_deref(),
        80,
        true,
    ) {
        Some(url) => html! {
            img src=(url) alt="" class="h-8 w-8 max-w-none flex-shrink-0 rounded-full object-cover";
        },
        None => html! {
            span class="flex h-8 w-8 flex-shrink-0 items-center justify-center rounded-full bg-neutral-200 text-neutral-600 text-xs" {
                (initials(label))
            }
        },
    }
}
