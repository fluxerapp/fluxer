// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::{
    acl,
    api::types::{ReportEntry, SearchReportsResponse},
    config::AdminConfig,
    middleware::auth::AuthContext,
    templates::{
        components::{
            alert::{AlertVariant, alert},
            drawer::{DrawerSide, DrawerWidth, drawer},
            enforcement_fields::{can_take_action, take_action_href},
            form::csrf_input,
            page_container::page_header_with_back,
            report_category::{
                message_lookup_href, reason_repeats_category, report_category,
                report_queue_group_href, report_queue_view_switch,
            },
            report_quick_actions::{QuickActions, QuickSubject, ResolveTarget, quick_actions_card},
            report_webhook::reported_webhook,
            section_card::section_card,
        },
        layout::admin_layout,
        pages::{
            report_detail::{
                LiveProfile, offers_support, profile_snapshot_section, report_message_context,
                resolve_fields,
            },
            report_groups::group_url,
            reports_list::{
                ReportFilters, reported_guild_cell, reported_user_cell, reported_user_label,
                reported_webhook_author, reporter_cell, reports_url,
            },
        },
    },
    utils::{
        plural::count_noun,
        timestamps::{admin_timestamp_unix, format_admin_timestamp, format_age},
    },
};
use maud::{Markup, PreEscaped, html};

const RECENT_SECONDS: i64 = 15 * 60;
const MESSAGE_CONTEXT_AROUND: usize = 2;

pub struct ReportGroupView<'a> {
    pub target_key: &'a str,
    pub filters: &'a ReportFilters<'a>,
    pub reports: &'a SearchReportsResponse,
    pub message_reports: &'a [ReportEntry],
    pub page: u32,
    pub page_size: u32,
    pub loaded_at: i64,
    pub after: Option<i64>,
    pub csrf_token: &'a str,
    pub in_queue: bool,
    pub profile: Option<(&'a ReportEntry, &'a LiveProfile)>,
}

struct Section<'a> {
    anchor: String,
    title: String,
    message_id: Option<&'a str>,
    reports: Vec<&'a ReportEntry>,
}

fn sections<'a>(reports: &'a [ReportEntry]) -> Vec<Section<'a>> {
    let mut sections: Vec<Section<'a>> = Vec::new();
    for report in reports {
        let (anchor, title, message_id) = match (report.report_type, &report.reported_message_id) {
            (0, Some(message_id)) => (
                format!("message-{message_id}"),
                "Reported message".to_owned(),
                Some(message_id.as_str()),
            ),
            (2, _) => (
                "community".to_owned(),
                "Reports about the community".to_owned(),
                None,
            ),
            _ => (
                "account".to_owned(),
                "Reports about the account".to_owned(),
                None,
            ),
        };
        match sections.iter_mut().find(|section| section.anchor == anchor) {
            Some(section) => section.reports.push(report),
            None => sections.push(Section {
                anchor,
                title,
                message_id,
                reports: vec![report],
            }),
        }
    }
    sections
}

fn group_title(target_key: &str, report: Option<&ReportEntry>) -> String {
    let (kind, id) = target_key.split_once(':').unwrap_or(("report", target_key));
    match (kind, report) {
        ("user", Some(report)) => format!("Reports about {}", reported_user_label(report)),
        ("webhook", Some(report)) => format!(
            "Reports about the webhook {}",
            report
                .reported_webhook_name
                .as_deref()
                .or(report.reported_webhook_default_name.as_deref())
                .unwrap_or(id)
        ),
        ("guild", Some(report)) => format!(
            "Reports about the community {}",
            report.reported_guild_name.as_deref().unwrap_or(id)
        ),
        ("message", _) => format!("Reports about message {id}"),
        _ => format!("Reports about {id}"),
    }
}

fn target_identity(config: &AdminConfig, target_key: &str, report: &ReportEntry) -> Markup {
    match target_key.split_once(':').map(|(kind, _)| kind) {
        Some("user") => reported_user_cell(config, report),
        Some("webhook") => reported_webhook(config, report)
            .map(|webhook| reported_webhook_author(&webhook))
            .unwrap_or_default(),
        Some("guild") => reported_guild_cell(config, report),
        _ => html! {},
    }
}

fn has_acl(auth: &AuthContext, permission: &str) -> bool {
    auth.admin_user
        .as_ref()
        .is_some_and(|admin| acl::has_permission(&admin.acls, permission))
}

fn filed_after(report: &ReportEntry, after: Option<i64>) -> bool {
    after
        .is_some_and(|after| admin_timestamp_unix(&report.reported_at).is_some_and(|at| at > after))
}

pub fn report_group_page(
    config: &AdminConfig,
    auth: &AuthContext,
    view: &ReportGroupView<'_>,
) -> Markup {
    let reports = &view.reports.reports;
    let first = reports.first();
    let title = group_title(view.target_key, first);
    let queue = reports_url(config, view.filters, 0, 25);
    let page_url = if view.in_queue {
        report_queue_group_href(&config.base_path, view.target_key)
    } else {
        group_url(config, view.filters, view.target_key)
    };
    let can_resolve = has_acl(auth, acl::REPORT_RESOLVE);
    let open: Vec<&ReportEntry> = reports.iter().filter(|report| report.status == 0).collect();
    let arrived_later = reports
        .iter()
        .filter(|report| filed_after(report, view.after))
        .count();
    let content = html! {
        div id="report-group" class="space-y-6" {
            (page_header_with_back(&title, None, &queue, Some("Back to reports")))
            @if arrived_later > 0 {
                (alert(AlertVariant::Warning, None, html! {
                    @if arrived_later == 1 {
                        "1 report was filed after you opened this group. It was left open and is marked below."
                    } @else {
                        (arrived_later) " reports were filed after you opened this group. They were left open and are marked below."
                    }
                }))
            }
            @if reports.is_empty() {
                (section_card(None, None, None, html! {
                    p class="text-neutral-600 text-sm" { "No reports in this group match the filters." }
                }))
            } @else {
                div class="grid grid-cols-1 gap-6 lg:grid-cols-3" {
                    div class="space-y-6 lg:col-span-2" {
                        (summary_card(config, auth, view, first))
                        @if let Some((report, live)) = view.profile {
                            (profile_snapshot_section(config, report, live, "Profile at the newest report"))
                        }
                        @for section in sections(reports) {
                            (section_card_markup(config, auth, view, &section, can_resolve, &page_url))
                        }
                        (group_pagination(view, &page_url))
                    }
                    div class="space-y-6" {
                        @if view.in_queue {
                            (queue_card(&config.base_path, view, &open))
                        }
                        (group_quick_actions(config, auth, view, &open, &page_url))
                        @if can_resolve && !open.is_empty() {
                            (resolve_all_card(&config.base_path, auth, view, &open, &page_url))
                        }
                    }
                }
            }
        }
        (drawer(
            "report-peek", "Report", None,
            DrawerSide::Right, DrawerWidth::Xl, None, None,
        ))
    };
    admin_layout(config, auth, &title, "reports", None, content)
}

fn group_quick_actions(
    config: &AdminConfig,
    auth: &AuthContext,
    view: &ReportGroupView<'_>,
    open: &[&ReportEntry],
    page_url: &str,
) -> Markup {
    let subject = match view.target_key.split_once(':') {
        Some(("user", id)) => QuickSubject::User {
            id,
            bot: open
                .first()
                .is_some_and(|report| report.reported_user_bot == Some(true)),
        },
        Some(("guild", id)) => QuickSubject::Guild(id),
        _ => QuickSubject::Other,
    };
    let contexts = view.message_reports.iter().collect::<Vec<_>>();
    quick_actions_card(&QuickActions {
        base: &config.base_path,
        acls: auth.acls(),
        csrf_token: view.csrf_token,
        open,
        contexts: &contexts,
        subject,
        resolve: ResolveTarget::Group {
            back: page_url,
            loaded_at: view.loaded_at,
            in_queue: view.in_queue,
        },
        refresh_target: "#report-group",
        self_hosted: config.self_hosted,
    })
}

fn summary_card(
    config: &AdminConfig,
    auth: &AuthContext,
    view: &ReportGroupView<'_>,
    first: Option<&ReportEntry>,
) -> Markup {
    let base = &config.base_path;
    let reports = &view.reports.reports;
    let shown = reports.len() as u64;
    let reporters = reports
        .iter()
        .map(|report| report.reporter_id.as_deref().unwrap_or("anonymous"))
        .collect::<std::collections::HashSet<_>>()
        .len() as u64;
    let open = reports.iter().filter(|report| report.status == 0).count() as u64;
    let oldest = reports.first().map(|report| report.reported_at.as_str());
    let newest = reports.last().map(|report| report.reported_at.as_str());
    let (kind, id) = view
        .target_key
        .split_once(':')
        .unwrap_or(("report", view.target_key));
    let open_ids = reports
        .iter()
        .filter(|report| report.status == 0)
        .map(|report| report.report_id.as_str())
        .collect::<Vec<_>>()
        .join(",");
    html! {
        (section_card(None, None, None, html! {
            div class="flex flex-col gap-3" {
                @if let Some(report) = first {
                    (target_identity(config, view.target_key, report))
                }
                p class="text-neutral-700 text-sm" data-report-group-summary="" {
                    (count_noun(shown, "report", "reports")) " from " (count_noun(reporters, "reporter", "reporters"))
                    @if open != shown {
                        ", " (open) " of them open"
                    }
                    "."
                    @if view.reports.total > shown {
                        " This page shows the oldest " (shown) " of " (view.reports.total) "."
                    }
                }
                @if let (Some(oldest), Some(newest)) = (oldest, newest) {
                    p class="text-neutral-500 text-sm" {
                        "Oldest filed " (format_admin_timestamp(oldest))
                        @if newest != oldest {
                            ", newest filed " (format_admin_timestamp(newest))
                        }
                        "."
                    }
                }
                div class="flex flex-wrap gap-4 text-sm" {
                    @match kind {
                        "user" => {
                            a href={(base) "/users/" (id)} class="text-blue-600 hover:underline" { "Open the user" }
                            a href={(base) "/users/" (id) "?tab=reports"} class="text-blue-600 hover:underline" { "Every report about this user" }
                            @if can_take_action(auth.acls()) {
                                a href=(take_action_href(base, id, Some(open_ids.as_str()).filter(|ids| !ids.is_empty()), None))
                                    class="text-blue-600 hover:underline" { "Take action" }
                            }
                        }
                        "guild" => {
                            a href={(base) "/guilds/" (id)} class="text-blue-600 hover:underline" { "Open the community" }
                        }
                        _ => {}
                    }
                }
            }
        }))
    }
}

fn section_card_markup(
    config: &AdminConfig,
    auth: &AuthContext,
    view: &ReportGroupView<'_>,
    section: &Section<'_>,
    can_resolve: bool,
    page_url: &str,
) -> Markup {
    let base = &config.base_path;
    let first = section.reports[0];
    let context = section.message_id.and_then(|message_id| {
        view.message_reports
            .iter()
            .find(|report| report.reported_message_id.as_deref() == Some(message_id))
            .and_then(|report| {
                report_message_context(
                    config,
                    report,
                    can_take_action(auth.acls()),
                    Some(MESSAGE_CONTEXT_AROUND),
                )
            })
    });
    let open: Vec<&ReportEntry> = section
        .reports
        .iter()
        .copied()
        .filter(|report| report.status == 0)
        .collect();
    let count = section.reports.len() as u64;
    html! {
        div id=(section.anchor) class="scroll-mt-4 overflow-hidden rounded-lg border border-neutral-200 bg-white"
            data-report-group-section=(section.anchor) {
            div class="flex flex-col gap-1 px-4 pt-4 sm:px-6 sm:pt-6" {
                h2 class="font-semibold text-base text-neutral-900" { (section.title) }
                p class="text-neutral-500 text-sm" {
                    (count_noun(count, "report", "reports"))
                    @if section.message_id.is_some() { " about this message" }
                    @if let Some(channel_id) = &first.reported_channel_id {
                        " in "
                        a href=(message_lookup_href(base, channel_id, section.message_id))
                            class="text-blue-600 hover:underline" {
                            @if let Some(name) = &first.reported_channel_name {
                                "#" (name)
                            } @else {
                                "a direct message"
                            }
                        }
                    }
                }
            }
            @if section.message_id.is_some() {
                div class="py-2" {
                    @if let Some(context) = context {
                        (context)
                    } @else {
                        p class="px-4 py-2 text-neutral-500 text-sm sm:px-6" {
                            "The message is shown on the page of each report."
                        }
                    }
                }
            }
            ul class="divide-y divide-neutral-200 border-neutral-200 border-t" {
                @for report in &section.reports {
                    (report_item(config, auth, report, view, can_resolve, page_url))
                }
            }
            @if can_resolve && open.len() > 1 {
                details class="border-neutral-200 border-t px-4 py-3 sm:px-6" {
                    summary class="cursor-pointer font-medium text-neutral-900 text-sm" {
                        "Resolve these " (open.len()) " reports"
                    }
                    div class="pt-3" {
                        (resolve_form(base, auth, view, &open, page_url, &format!("{}-", section.anchor), &format!("Resolve {} reports", open.len())))
                    }
                }
            }
        }
    }
}

fn report_item(
    config: &AdminConfig,
    auth: &AuthContext,
    report: &ReportEntry,
    view: &ReportGroupView<'_>,
    can_resolve: bool,
    page_url: &str,
) -> Markup {
    let base = &config.base_path;
    let age = admin_timestamp_unix(&report.reported_at).map(|at| view.loaded_at - at);
    let later = filed_after(report, view.after);
    let reason_label = report
        .reason
        .as_deref()
        .map(|reason| report.reason_label.as_deref().unwrap_or(reason));
    let repeats = report
        .category
        .as_deref()
        .zip(reason_label)
        .is_some_and(|(category, label)| reason_repeats_category(category, label));
    let priority = report.reason_highest_priority == Some(true);
    html! {
        li class=(if later { "flex flex-col gap-2 bg-amber-50 px-4 py-3 sm:px-6" } else { "flex flex-col gap-2 px-4 py-3 sm:px-6" })
            data-report-group-item=(report.report_id) {
            div class="flex flex-wrap items-start justify-between gap-3" {
                div class="min-w-0 flex flex-col gap-1" {
                    (reporter_cell(config, report))
                    div class="text-neutral-600 text-xs" {
                        "Filed " (format_admin_timestamp(&report.reported_at))
                        @if let Some(age) = age {
                            ", " (format_age(age))
                        }
                    }
                    @if later {
                        div class="font-medium text-amber-800 text-xs" { "Filed after you opened this group" }
                    } @else if age.is_some_and(|age| age < RECENT_SECONDS) {
                        div class="font-medium text-amber-800 text-xs" { "Filed in the last 15 minutes" }
                    }
                }
                div class="flex flex-shrink-0 items-center gap-3" {
                    @if report.status != 0 {
                        span class="text-neutral-500 text-xs" { "Resolved" }
                    }
                    button type="button"
                        data-drawer-open="report-peek"
                        data-drawer-href={(base) "/reports/" (report.report_id) "/fragment"}
                        data-drawer-title={"Report " (report.report_id)}
                        popovertarget="report-peek"
                        hx-get={(base) "/reports/" (report.report_id) "/fragment"}
                        hx-target="#report-peek-body"
                        hx-swap="innerHTML"
                        aria-label={"Peek report " (report.report_id)}
                        class="rounded-md border border-neutral-300 px-3 py-1 font-medium text-neutral-700 text-sm hover:bg-neutral-50" {
                        "Peek"
                    }
                    a href={(base) "/reports/" (report.report_id)}
                        class="font-medium text-blue-600 text-sm hover:underline" {
                        "Details " (PreEscaped("&rarr;"))
                    }
                }
            }
            div class="flex flex-wrap gap-x-3 gap-y-1 text-xs" {
                @if let Some(category) = &report.category {
                    span class=(if repeats && priority { "font-medium text-red-700" } else { "text-neutral-700" }) {
                        (report_category(category))
                    }
                }
                @if !repeats && let (Some(reason), Some(label)) = (&report.reason, reason_label) {
                    span class=(if priority { "font-medium text-red-700" } else { "text-neutral-500" }) data-report-reason=(reason) {
                        (label)
                    }
                }
            }
            @if let Some(info) = report.additional_info.as_deref().filter(|info| !info.trim().is_empty()) {
                p class="whitespace-pre-wrap break-words text-neutral-700 text-sm" { (info) }
            }
            @if can_resolve && report.status == 0 {
                details {
                    summary class="cursor-pointer text-neutral-700 text-sm" { "Resolve this report" }
                    div class="pt-3" {
                        (resolve_form(base, auth, view, &[report], page_url, &format!("report-{}-", report.report_id), "Resolve report"))
                    }
                }
            }
        }
    }
}

fn resolve_form(
    base: &str,
    auth: &AuthContext,
    view: &ReportGroupView<'_>,
    reports: &[&ReportEntry],
    page_url: &str,
    id_prefix: &str,
    submit_label: &str,
) -> Markup {
    let ids = reports
        .iter()
        .map(|report| report.report_id.as_str())
        .collect::<Vec<_>>()
        .join(",");
    html! {
        form method="post" action={(base) "/reports/group/resolve"} class="flex flex-col gap-3" {
            (csrf_input(view.csrf_token))
            input type="hidden" name="report_ids" value=(ids);
            input type="hidden" name="back" value=(page_url);
            input type="hidden" name="loaded_at" value=(view.loaded_at);
            @if view.in_queue {
                input type="hidden" name="queue" value="1";
            }
            (resolve_fields(id_prefix, offers_support(auth.acls(), reports)))
            button type="submit"
                class="inline-flex w-full items-center justify-center gap-2 \
                       font-medium rounded-lg bg-neutral-900 text-white \
                       px-4 py-2 text-sm" {
                (submit_label)
            }
        }
    }
}

fn resolve_all_card(
    base: &str,
    auth: &AuthContext,
    view: &ReportGroupView<'_>,
    open: &[&ReportEntry],
    page_url: &str,
) -> Markup {
    let count = open.len() as u64;
    html! {
        div class="lg:sticky lg:top-4" {
            (section_card(Some("Resolve all"), None, None, html! {
                p class="text-neutral-600 text-sm" {
                    "Resolves the " (count_noun(count, "open report", "open reports"))
                    " on this page with one outcome and one comment. Each report still gets its own audit log entry and each reporter their own notice. Reports filed after this page loaded are left open."
                }
                (resolve_form(base, auth, view, open, page_url, "all-", &format!("Resolve {}", count_noun(count, "report", "reports"))))
            }))
        }
    }
}

fn queue_card(base: &str, view: &ReportGroupView<'_>, open: &[&ReportEntry]) -> Markup {
    let ids = open
        .iter()
        .map(|report| report.report_id.as_str())
        .collect::<Vec<_>>()
        .join(",");
    let expires = open
        .iter()
        .filter_map(|report| report.review_claim.as_ref())
        .map(|claim| claim.expires_at.as_str())
        .min();
    html! {
        (section_card(Some("Report queue"), None, None, html! {
            div class="flex flex-col gap-3" data-report-queue-bar="" {
                (report_queue_view_switch(base, true, open.first().map(|report| report.report_id.as_str()), view.target_key))
                p class="text-neutral-600 text-sm" {
                    "When every report here is resolved, the next user or community opens."
                    @if let Some(expires) = expires {
                        " Others see these reports as being reviewed by you until " (format_admin_timestamp(expires)) "."
                    }
                }
                form method="post" action={(base) "/reports/queue/group-skip"} {
                    (csrf_input(view.csrf_token))
                    input type="hidden" name="target" value=(view.target_key);
                    input type="hidden" name="report_ids" value=(ids);
                    button type="submit"
                        class="inline-flex w-full items-center justify-center rounded-lg border \
                               border-neutral-300 bg-white px-4 py-2 font-medium text-neutral-800 \
                               text-sm hover:bg-neutral-50" {
                        "Skip for now"
                    }
                }
                a href={(base) "/reports"} class="text-center text-blue-600 text-sm hover:underline" {
                    "Stop the queue"
                }
            }
        }))
    }
}

fn group_pagination(view: &ReportGroupView<'_>, page_url: &str) -> Markup {
    let total_pages = view
        .reports
        .total
        .div_ceil(u64::from(view.page_size))
        .max(1);
    if total_pages <= 1 {
        return html! {};
    }
    let link = |page: u32| format!("{page_url}&page={page}");
    crate::templates::components::pagination::pager_with_missing(
        (view.page > 0).then(|| link(view.page - 1)),
        Some(format!(
            "Page {} of {total_pages}",
            u64::from(view.page) + 1
        )),
        (u64::from(view.page) + 1 < total_pages).then(|| link(view.page + 1)),
        true,
    )
}
