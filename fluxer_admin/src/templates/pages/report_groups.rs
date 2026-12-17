// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::{
    api::types::{ReportGroupEntry, ReportGroupsResponse, ReportReasonEntry},
    config::AdminConfig,
    middleware::auth::AuthContext,
    templates::{
        components::{
            page_container::page_header_with_actions,
            report_category::report_category_label,
            report_webhook::reported_webhook,
            table::{empty_state, table, table_body, table_container, table_head},
        },
        layout::admin_layout,
        pages::reports_list::{
            ReportFilters, encode_params, filter_params, filters_card, report_queue_card,
            reported_guild_cell, reported_user_cell, reported_webhook_author, reports_pagination,
            view_switch,
        },
    },
    utils::{
        plural::count_noun,
        timestamps::{admin_timestamp_unix, format_admin_timestamp, format_age},
    },
};
use maud::{Markup, html};

const SHOWN_MESSAGES: usize = 3;

#[allow(clippy::too_many_arguments)]
pub fn report_groups_page(
    config: &AdminConfig,
    auth: &AuthContext,
    result: Option<&ReportGroupsResponse>,
    filters: &ReportFilters<'_>,
    reasons: Option<&[ReportReasonEntry]>,
    page: u32,
    limit: u32,
) -> Markup {
    let now = time::OffsetDateTime::now_utc().unix_timestamp();
    let content = html! {
        div class="space-y-6" {
            (page_header_with_actions("Reports", None, html! {
                @if let Some(result) = result {
                    p class="text-neutral-500 text-sm" {
                        (count_noun(result.total, "group", "groups"))
                        " of reports about the same user, webhook or community"
                    }
                }
            }))
            (report_queue_card(config, filters.queue))
            (view_switch(config, filters))
            (filters_card(config, filters, reasons, limit))
            @if let Some(result) = result {
                @if result.groups.is_empty() {
                    (empty_state("No reports found."))
                } @else {
                    (groups_table(config, filters, &result.groups, now))
                    (reports_pagination(config, filters, page, limit, result.total))
                }
            } @else {
                (empty_state("Failed to load reports."))
            }
        }
    };
    admin_layout(config, auth, "Reports", "reports", None, content)
}

pub(crate) fn group_url(
    config: &AdminConfig,
    filters: &ReportFilters<'_>,
    target_key: &str,
) -> String {
    let mut params = vec![("target".to_owned(), target_key.to_owned())];
    params.extend(filter_params(filters));
    format!(
        "{}/reports/group?{}",
        config.base_path,
        encode_params(&params)
    )
}

fn groups_table(
    config: &AdminConfig,
    filters: &ReportFilters<'_>,
    groups: &[ReportGroupEntry],
    now: i64,
) -> Markup {
    let headers = [
        "Reported",
        "Reports",
        "Categories",
        "Reported messages",
        "Filed",
        "",
    ];
    html! {
        div data-report-groups="true" {
            (table_container(table(html! {
                (table_head(html! {
                    tr {
                        @for header in headers {
                            th class="whitespace-nowrap px-3 py-3 text-left font-medium text-neutral-600 text-xs" { (header) }
                        }
                    }
                }))
                (table_body(html! {
                    @for group in groups {
                        (group_row(config, filters, group, now))
                    }
                }))
            })))
        }
    }
}

fn target_label(group: &ReportGroupEntry) -> &'static str {
    match group.target_type.as_str() {
        "user" => "Account and its messages",
        "webhook" => "Webhook messages",
        "guild" => "Community",
        "message" => "Message with an unknown author",
        _ => "Report",
    }
}

fn target_cell(config: &AdminConfig, group: &ReportGroupEntry) -> Markup {
    let Some(report) = &group.sample_report else {
        return html! { span class="font-mono text-neutral-700 text-sm" { (group.target_id) } };
    };
    match group.target_type.as_str() {
        "user" => reported_user_cell(config, report),
        "webhook" => match reported_webhook(config, report) {
            Some(webhook) => reported_webhook_author(&webhook),
            None => html! { span class="font-mono text-sm" { (group.target_id) } },
        },
        "guild" => reported_guild_cell(config, report),
        _ => html! { span class="font-mono text-neutral-700 text-sm" { (group.target_id) } },
    }
}

fn filed_line(label: &str, iso: &str, now: i64) -> Markup {
    let age = admin_timestamp_unix(iso).map(|at| format_age(now - at));
    html! {
        div class="text-neutral-600 text-xs" title=(format_admin_timestamp(iso)) {
            (label) " " (age.unwrap_or_else(|| format_admin_timestamp(iso)))
        }
    }
}

fn group_row(
    config: &AdminConfig,
    filters: &ReportFilters<'_>,
    group: &ReportGroupEntry,
    now: i64,
) -> Markup {
    let href = group_url(config, filters, &group.target_key);
    let priority: Vec<_> = group
        .reasons
        .iter()
        .filter(|reason| reason.highest_priority)
        .collect();
    html! {
        tr class="align-top transition-colors hover:bg-neutral-50" data-report-group=(group.target_key) {
            td class="px-3 py-3 text-sm [overflow-wrap:anywhere]" {
                div class="flex flex-col gap-1" {
                    (target_cell(config, group))
                    span class="text-neutral-500 text-xs" { (target_label(group)) }
                }
            }
            td class="whitespace-nowrap px-3 py-3 text-sm" {
                a href=(href) class="font-medium text-blue-600 hover:underline" {
                    (count_noun(group.report_count, "report", "reports"))
                }
                div class="text-neutral-500 text-xs" {
                    "from " (count_noun(group.reporter_count, "reporter", "reporters"))
                }
            }
            td class="px-3 py-3 text-sm" {
                div class="flex flex-col gap-0.5" {
                    @for reason in &priority {
                        span class="font-medium text-red-700 text-xs" data-report-reason=(reason.value) {
                            (reason.label) " (" (reason.count) ")"
                        }
                    }
                    @for category in &group.categories {
                        span class="text-neutral-700 text-xs" data-report-category=(category.value) {
                            (report_category_label(&category.value)) " (" (category.count) ")"
                        }
                    }
                }
            }
            td class="px-3 py-3 text-sm" {
                @if group.messages.is_empty() {
                    span class="text-neutral-400 text-xs" { "None" }
                } @else {
                    div class="flex flex-col gap-0.5" {
                        @for message in group.messages.iter().take(SHOWN_MESSAGES) {
                            a href={(href) "#message-" (message.value)}
                                class="font-mono text-blue-600 text-xs hover:underline" {
                                (message.value)
                            }
                            span class="mb-1 text-neutral-500 text-xs" {
                                (count_noun(message.count, "report", "reports"))
                            }
                        }
                        @if group.message_count > SHOWN_MESSAGES as u64 {
                            span class="text-neutral-500 text-xs" {
                                "and " (count_noun(group.message_count - SHOWN_MESSAGES as u64, "more message", "more messages"))
                            }
                        }
                    }
                }
            }
            td class="whitespace-nowrap px-3 py-3 text-sm" {
                (filed_line("Oldest", &group.oldest_reported_at, now))
                @if group.report_count > 1 {
                    (filed_line("Newest", &group.newest_reported_at, now))
                }
            }
            td class="whitespace-nowrap px-3 py-3 text-sm" {
                a href=(href)
                    class="inline-flex min-h-[36px] items-center justify-center rounded-md \
                           border border-neutral-300 px-3 py-1.5 font-medium \
                           text-neutral-700 text-sm transition-colors hover:border-neutral-400 \
                           hover:bg-neutral-50" {
                    "Open"
                }
            }
        }
    }
}
