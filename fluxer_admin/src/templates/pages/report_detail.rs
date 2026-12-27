// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::templates::components::report_category::{
    ACTIONED_OUTCOMES, message_lookup_href, report_outcome_label, report_queue_next_href,
    report_queue_view_switch, report_status, report_target_key, report_type, reported_guild_icon,
};

use crate::{
    acl,
    api::{
        generated::types::{
            AdminUserCustomStatusResponse, EnforcementKindType, UpdateReportRequestResolution,
        },
        types::{
            AdminUser, GuildDetailInfo, ReportEntry, ReportFlowAnswerStepEntry,
            ReportFlowAnswersEntry, ReportProfileSnapshot, ReportProfileSnapshotAsset,
        },
    },
    config::AdminConfig,
    middleware::auth::AuthContext,
    templates::{
        components::{
            alert::{AlertVariant, alert},
            badge::{BadgeVariant, badge},
            custom_status::{CUSTOM_STATUS_ID, CustomStatusForm, custom_status_body},
            data_field::{
                data_field, data_field_link_mono, data_field_mono, data_field_muted,
                data_field_text,
            },
            enforcement_fields::{
                BasisFields, DecisionFields, FIELD_HELP_CLASS, TakeAction, basis_fields,
                can_take_action, take_action_href,
            },
            form::{
                Checkbox, FORM_CONTROL_CLASS, FORM_LABEL_CLASS, csrf_input, danger_button,
                form_actions, opt_out_checkbox, select_chevron, submit_button,
            },
            media::user_avatar_url,
            message_data::ordered_messages,
            message_list::message_list,
            nsfw_indicators::{
                adult_content_badge, channel_nsfw_state_badge, content_warning_badge,
            },
            page_container::page_header_with_back,
            report_category::report_category,
            report_quick_actions::{QuickActions, QuickSubject, ResolveTarget, quick_actions_card},
            report_webhook::{
                ReportedWebhook, reported_webhook, webhook_creator_badges, webhook_creator_link,
                webhook_identity,
            },
            resource_link::{ResourceType, resource_link},
            section_card::section_card,
            staff_notes::{StaffNote, StaffNoteForm, staff_notes_section},
            support::{SupportOrigin, can_offer_support, support_href},
            user_display::user_link,
        },
        layout::admin_layout,
    },
    utils::{timestamps::format_admin_timestamp, user_tag::user_tag},
};
use maud::{Markup, html};

#[derive(Default)]
pub struct LiveProfile {
    pub user: Option<AdminUser>,
    pub guild: Option<GuildDetailInfo>,
    pub custom_status: Option<AdminUserCustomStatusResponse>,
}

pub fn custom_status_subject(report: &ReportEntry) -> Option<&str> {
    match report.report_type {
        1 => report.reported_user_id.as_deref(),
        _ => None,
    }
}

fn status_badge(status: i32) -> Markup {
    let (label, variant) = report_status(status);
    html! {
        span class="inline-flex w-fit self-start" {
            (badge(label, variant))
        }
    }
}

fn reporter_label(report: &ReportEntry) -> String {
    if let Some(tag) = &report.reporter_tag {
        return tag.to_owned();
    }
    if let Some(username) = &report.reporter_username {
        let discriminator = report.reporter_discriminator.as_deref().unwrap_or("0000");
        return user_tag(username, discriminator, false);
    }
    if let Some(email) = &report.reporter_email {
        return email.to_owned();
    }
    "Anonymous".to_owned()
}

fn reported_user_label(report: &ReportEntry) -> String {
    if let Some(tag) = &report.reported_user_tag {
        return tag.to_owned();
    }
    if let Some(username) = &report.reported_user_username {
        let discriminator = report
            .reported_user_discriminator
            .as_deref()
            .unwrap_or("0000");
        return user_tag(username, discriminator, false);
    }
    format!(
        "User {}",
        report.reported_user_id.as_deref().unwrap_or("unknown")
    )
}

fn has_acl(auth: &AuthContext, permission: &str) -> bool {
    acl::has_permission(auth.acls(), permission)
}

fn basic_info_section(config: &AdminConfig, report: &ReportEntry, show_pii: bool) -> Markup {
    let base = &config.base_path;
    html! {
        (section_card(Some("Basic Information"), None, None, html! {
            div class="grid grid-cols-1 sm:grid-cols-2 gap-4" {
                (data_field_mono("Report ID", &report.report_id))
                (data_field_text("Reported At", &format_admin_timestamp(&report.reported_at)))
                (data_field_text("Type", report_type(report.report_type).0))
                (category_field(report))
                (reason_field(report))
                @if let Some(ref reporter_id) = report.reporter_id {
                    (data_field_link_mono("Reporter", &format!("{base}/users/{reporter_id}"), &reporter_label(report)))
                } @else {
                    (data_field_text("Reporter", &reporter_label(report)))
                }
                @if show_pii {
                    @if let Some(ref value) = report.reporter_email {
                        (data_field_text("Reporter Email", value))
                    }
                    @if let Some(ref value) = report.reporter_full_legal_name {
                        (data_field_text("Full Legal Name", value))
                    }
                    @if let Some(ref value) = report.reporter_country_of_residence {
                        (data_field_text("Country of Residence", value))
                    }
                }
                (data_field("Status", status_badge(report.status)))
            }
        }))
    }
}

fn category_field(report: &ReportEntry) -> Markup {
    match report
        .category
        .as_deref()
        .filter(|category| !category.is_empty())
    {
        Some(category) => data_field(
            "Category",
            html! {
                p class="text-sm text-gray-900 break-words" { (report_category(category)) }
            },
        ),
        None => data_field_text("Category", ""),
    }
}

fn reason_field(report: &ReportEntry) -> Markup {
    let Some(ref reason) = report.reason else {
        return html! {};
    };
    html! {
        (data_field("Reason", html! {
            div class="flex flex-wrap items-center gap-2" data-report-reason=(reason) {
                span class="text-sm text-gray-900 break-words" {
                    (report.reason_label.as_deref().unwrap_or(reason))
                }
                span class="font-mono text-neutral-500 text-xs break-all" { (reason) }
                @if report.reason_highest_priority == Some(true) {
                    (badge("Highest priority", BadgeVariant::Danger))
                }
            }
        }))
    }
}

fn answer_step_line(step: &ReportFlowAnswerStepEntry) -> String {
    let answers = step
        .option_label
        .as_deref()
        .or(step.option_id.as_deref())
        .into_iter()
        .chain(step.items.iter().map(|item| item.label.as_str()))
        .collect::<Vec<_>>();
    if answers.is_empty() {
        step.screen_title.clone()
    } else {
        format!("{}: {}", step.screen_title, answers.join(", "))
    }
}

fn surface_label(surface: &str) -> &str {
    match surface {
        "in_app" => "In app",
        "dsa" => "DSA form",
        other => other,
    }
}

fn report_answers_section(report: &ReportEntry) -> Markup {
    let Some(ref flow) = report.flow else {
        return html! {};
    };
    html! {
        (section_card(Some("Report Answers"), None, None, html! {
            div class="space-y-4" data-report-answers="" {
                (answer_steps(flow))
                div class="space-y-1 text-neutral-500 text-sm" {
                    @if let Some(ref locale) = flow.locale {
                        p { "Shown to the reporter in " (locale) }
                    }
                    p { "Form revision " span class="font-mono" { (flow.revision_hash) } }
                    p { "Surface: " (surface_label(&flow.surface)) }
                    @if report.reporter_good_faith_confirmed == Some(true) {
                        p { "Good-faith statement: Confirmed" }
                    }
                }
            }
        }))
    }
}

fn answer_steps(flow: &ReportFlowAnswersEntry) -> Markup {
    html! {
        ol class="space-y-2" {
            @for (index, step) in flow.steps.iter().enumerate() {
                li class="flex gap-3 text-sm text-neutral-900" data-report-answer-step=(step.screen_id) {
                    span class="w-6 flex-shrink-0 text-right font-mono text-neutral-500" {
                        (index + 1) "."
                    }
                    span class="min-w-0 break-words" { (answer_step_line(step)) }
                }
            }
        }
    }
}

fn snapshot_note() -> Markup {
    html! {
        span class="text-neutral-500 text-xs italic" { "(at time of report)" }
    }
}

fn guild_content_badges(report: &ReportEntry) -> Markup {
    let fallback = report
        .reported_guild_nsfw_level
        .filter(|_| report.reported_guild_nsfw.is_none())
        .map(|level| level == 3);
    let adult = report.reported_guild_nsfw.or(fallback).unwrap_or(false);
    let show_cw = report.reported_guild_content_warning_level == Some(1);
    if !adult && !show_cw {
        return html! {};
    }
    html! {
        span class="mt-1 inline-flex flex-wrap items-center gap-2" {
            (adult_content_badge(adult, None))
            (content_warning_badge(
                report.reported_guild_content_warning_level,
                report.reported_guild_content_warning_text.as_deref(),
                false,
            ))
            (snapshot_note())
        }
    }
}

fn channel_content_badges(report: &ReportEntry) -> Markup {
    let is_nsfw = report
        .reported_channel_effective_nsfw
        .or(report.reported_channel_nsfw)
        .unwrap_or(false);
    let warning_level = report
        .reported_channel_effective_content_warning_level
        .or(report.reported_channel_content_warning_level);
    let warning_text = report
        .reported_channel_effective_content_warning_text
        .as_deref()
        .or(report.reported_channel_content_warning_text.as_deref());
    if !is_nsfw && warning_level != Some(1) {
        return html! {};
    }
    html! {
        span class="mt-1 inline-flex flex-wrap items-center gap-2" {
            (channel_nsfw_state_badge(
                is_nsfw,
                report.reported_channel_nsfw_override,
                None,
                report.reported_guild_nsfw,
                warning_level,
                warning_text,
                true,
            ))
            (snapshot_note())
        }
    }
}

fn reported_entity_section(config: &AdminConfig, report: &ReportEntry) -> Markup {
    html! {
        (section_card(Some("Reported Entity"), None, None, html! {
            div class="grid grid-cols-1 gap-4" {
                @match report.report_type {
                    0 => {
                        @if let Some(webhook) = reported_webhook(config, report) {
                            (reported_webhook_fields(config, report, &webhook))
                        } @else {
                            (reported_user_field(config, "User", report))
                        }
                        (reported_message_fields(config, report))
                        (reported_guild_field(config, report))
                    }
                    1 => {
                        (reported_user_field(config, "User", report))
                        (reported_guild_field(config, report))
                    }
                    2 => {
                        (reported_guild_field(config, report))
                    }
                    _ => {
                        (data_field_text("Entity", "Unknown"))
                    }
                }
                @if let Some(ref invite) = report.reported_guild_invite_code {
                    (data_field_text("Guild Invite Code", invite))
                }
            }
        }))
    }
}

fn reported_user_field(config: &AdminConfig, label: &str, report: &ReportEntry) -> Markup {
    let base = &config.base_path;
    html! {
        @if let Some(ref id) = report.reported_user_id {
            (data_field(label, html! {
                span class="inline-flex flex-wrap items-center gap-2" {
                    a href={(base) "/users/" (id)} class="inline-flex items-center gap-2 text-neutral-900 underline decoration-neutral-300 hover:text-neutral-600 hover:decoration-neutral-500" {
                        img
                            src=(user_avatar_url(config, id, report.reported_user_avatar_hash.as_deref(), 80, true))
                            alt=(format!("{}'s avatar", reported_user_label(report)))
                            class="h-8 w-8 rounded-full object-cover";
                        span { (reported_user_label(report)) }
                    }
                    @if report.reported_user_bot == Some(true) {
                        span class="inline-flex" data-report-user-bot=(id) {
                            (badge("Bot", BadgeVariant::Info))
                        }
                    }
                }
            }))
        } @else {
            (data_field_text(label, &reported_user_label(report)))
        }
    }
}

fn reported_webhook_fields(
    config: &AdminConfig,
    report: &ReportEntry,
    webhook: &ReportedWebhook<'_>,
) -> Markup {
    let base = &config.base_path;
    let moved_channel = webhook
        .channel_id
        .filter(|id| Some(*id) != report.reported_channel_id.as_deref());
    let moved_guild = webhook
        .guild_id
        .filter(|id| Some(*id) != report.reported_guild_id.as_deref());
    html! {
        (data_field("Webhook", webhook_identity(webhook)))
        (data_field_link_mono("Webhook ID", &webhook.reports_href, webhook.id))
        @if let Some(configured_name) = webhook.configured_name {
            (data_field_text("Configured Name", configured_name))
        }
        @if let Some(ref avatar_url) = webhook.configured_avatar_url {
            (data_field("Configured Avatar", html! {
                img src=(avatar_url) alt="Configured webhook avatar" data-report-webhook-configured-avatar
                    class="h-8 w-8 rounded-full object-cover";
            }))
        }
        @if let Some(ref kind) = webhook.kind {
            (data_field_text("Webhook Type", kind))
        }
        @if let Some(ref created_at) = webhook.created_at {
            (data_field_text("Webhook Created", created_at))
        }
        @if let Some(channel_id) = moved_channel {
            (data_field_link_mono("Webhook Channel ID", &message_lookup_href(base, channel_id, None), channel_id))
        }
        @if let Some(guild_id) = moved_guild {
            (data_field_link_mono("Webhook Guild ID", &format!("{base}/guilds/{guild_id}"), guild_id))
        }
        @if let Some(ref application) = webhook.application {
            (data_field_link_mono("Application ID", &application.href, application.id))
        }
        @if webhook.record_deleted {
            (data_field_muted("Webhook Record", "Deleted before the report"))
        }
        @if let Some(ref creator) = webhook.creator {
            (data_field("Webhook Creator", html! {
                span class="inline-flex flex-wrap items-center gap-2" {
                    (webhook_creator_link(creator))
                    (webhook_creator_badges(creator))
                }
            }))
        }
    }
}

fn reported_message_fields(config: &AdminConfig, report: &ReportEntry) -> Markup {
    let base = &config.base_path;
    html! {
        @if let Some(ref message_id) = report.reported_message_id {
            @if let Some(ref channel_id) = report.reported_channel_id {
                (data_field_link_mono("Message ID", &message_lookup_href(base, channel_id, Some(message_id)), message_id))
            } @else {
                (data_field_mono("Message ID", message_id))
            }
        }
        @if let Some(ref channel_id) = report.reported_channel_id {
            (data_field_link_mono("Channel ID", &message_lookup_href(base, channel_id, report.reported_message_id.as_deref()), channel_id))
        }
        @if report.reported_channel_name.is_some()
            || report.reported_channel_nsfw == Some(true)
            || report.reported_channel_effective_nsfw == Some(true)
            || report.reported_channel_content_warning_level == Some(1)
            || report.reported_channel_effective_content_warning_level == Some(1) {
            div class="space-y-1" {
                @if let Some(ref name) = report.reported_channel_name {
                    (data_field_text("Channel Name", name))
                }
                (channel_content_badges(report))
            }
        }
    }
}

fn reported_guild_field(config: &AdminConfig, report: &ReportEntry) -> Markup {
    let base = &config.base_path;
    html! {
        @if report.reported_guild_id.is_some()
            || report.reported_guild_name.is_some()
            || report.reported_guild_nsfw == Some(true)
            || report.reported_guild_content_warning_level == Some(1) {
            div class="space-y-1" {
                @if let Some(ref guild_id) = report.reported_guild_id {
                    div class="flex min-w-0 items-center justify-between gap-4 py-2 text-sm" {
                        dt class="font-medium text-neutral-500" { "Guild" }
                        dd class="min-w-0 text-right text-neutral-900" {
                            a href={(base) "/guilds/" (guild_id)}
                                class="inline-flex min-w-0 items-center justify-end gap-2 text-blue-600 hover:underline" {
                                (reported_guild_icon(
                                    config,
                                    report,
                                    guild_id,
                                    report.reported_guild_name.as_deref().unwrap_or(guild_id),
                                ))
                                span class="truncate" {
                                    (report.reported_guild_name.as_deref().unwrap_or(guild_id))
                                }
                            }
                        }
                    }
                } @else if let Some(ref guild_name) = report.reported_guild_name {
                    (data_field_text("Guild", guild_name))
                }
                (guild_content_badges(report))
            }
        }
    }
}

fn additional_info_section(report: &ReportEntry) -> Markup {
    html! {
        @if let Some(ref info) = report.additional_info {
            (section_card(Some("Additional Information"), None, None, html! {
                p class="whitespace-pre-wrap break-words text-neutral-700" { (info) }
            }))
        }
    }
}

fn status_card(config: &AdminConfig, report: &ReportEntry) -> Markup {
    let base = &config.base_path;
    html! {
        (section_card(Some("Status"), None, None, html! {
            div class="mb-4 flex justify-start" {
                (status_badge(report.status))
            }
            @if let Some(ref resolved_at) = report.resolved_at {
                p class="text-sm text-neutral-500" {
                    span class="font-medium" { "Resolved at: " }
                    (format_admin_timestamp(resolved_at))
                }
            }
            @if let Some(label) = report.reporter_outcome.as_deref().and_then(report_outcome_label) {
                p class="text-sm text-neutral-500" data-report-outcome=[report.reporter_outcome.as_deref()] {
                    span class="font-medium" { "Outcome: " }
                    (label)
                }
            }
            @if let Some(ref resolved_by) = report.resolved_by_admin_id {
                p class="text-sm text-neutral-500" {
                    span class="font-medium" { "Resolved by: " }
                    (resource_link(base, ResourceType::User, resolved_by, html! {
                        (resolved_by)
                    }))
                }
            }
            @if let Some(ref comment) = report.public_comment {
                div class="mt-3 border-neutral-200 border-t pt-3" {
                    p class="mb-1 font-medium text-neutral-700 text-sm" { "Public comment:" }
                    p class="whitespace-pre-wrap break-words text-neutral-600 text-sm" {
                        (comment)
                    }
                }
            }
        }))
    }
}

fn take_action_subject(report: &ReportEntry) -> Option<&str> {
    match report.report_type {
        0 | 1 => report.reported_user_id.as_deref(),
        _ => None,
    }
}

fn quick_actions(
    config: &AdminConfig,
    auth: &AuthContext,
    report: &ReportEntry,
    csrf_token: &str,
    in_queue: bool,
) -> Markup {
    if report.status != 0 {
        return html! {};
    }
    let subject = match (
        take_action_subject(report),
        report.reported_guild_id.as_deref(),
    ) {
        (Some(id), _) => QuickSubject::User {
            id,
            bot: report.reported_user_bot == Some(true),
        },
        (None, Some(id)) if report.report_type == 2 => QuickSubject::Guild(id),
        _ => QuickSubject::Other,
    };
    quick_actions_card(&QuickActions {
        base: &config.base_path,
        acls: auth.acls(),
        csrf_token,
        open: &[report],
        contexts: &[report],
        subject,
        resolve: ResolveTarget::Report {
            report_id: &report.report_id,
            in_queue,
        },
        refresh_target: "#report-detail",
        self_hosted: config.self_hosted,
    })
}

fn review_claim_notice(auth: &AuthContext, report: &ReportEntry) -> Markup {
    let me = auth.admin_user.as_ref().map(|admin| admin.id.as_str());
    match report.review_claim.as_ref() {
        Some(claim) if report.status == 0 && Some(claim.admin_user_id.as_str()) != me => html! {
            div data-review-claim=(claim.admin_user_id) {
                (alert(AlertVariant::Warning, Some(&format!("Being reviewed by {}", claim.admin_tag)), html! {
                    p class="text-sm" {
                        "They opened this report from the queue at " (format_admin_timestamp(&claim.claimed_at))
                        ". The queue skips it for others until " (format_admin_timestamp(&claim.expires_at))
                        " unless they keep working on it."
                    }
                }))
            }
        },
        _ => html! {},
    }
}

fn queue_card(base: &str, report: &ReportEntry, csrf_token: &str) -> Markup {
    let mine = report.review_claim.as_ref();
    html! {
        (section_card(Some("Report queue"), None, None, html! {
            div class="flex flex-col gap-3" data-report-queue-bar="" {
                (report_queue_view_switch(base, false, Some(&report.report_id), &report_target_key(report)))
                @if report.status == 0 {
                    p class="text-neutral-600 text-sm" {
                        "When you resolve this report, the next pending one opens."
                        @if let Some(claim) = mine {
                            " Others see it as being reviewed by you until " (format_admin_timestamp(&claim.expires_at)) "."
                        }
                    }
                    form method="post" action={(base) "/reports/" (report.report_id) "/queue-skip"} {
                        (csrf_input(csrf_token))
                        button type="submit"
                            class="inline-flex w-full items-center justify-center rounded-lg border \
                                   border-neutral-300 bg-white px-4 py-2 font-medium text-neutral-800 \
                                   text-sm hover:bg-neutral-50" {
                            "Skip for now"
                        }
                    }
                } @else {
                    p class="text-neutral-600 text-sm" { "This report is already resolved." }
                    a href=(report_queue_next_href(base)) hx-boost="false"
                        class="inline-flex w-full items-center justify-center rounded-lg bg-neutral-900 \
                               px-4 py-2 font-medium text-sm text-white" {
                        "Next report"
                    }
                }
                a href={(base) "/reports"} class="text-center text-blue-600 text-sm hover:underline" {
                    "Stop the queue"
                }
            }
        }))
    }
}

fn actions_card(
    config: &AdminConfig,
    auth: &AuthContext,
    report: &ReportEntry,
    csrf_token: &str,
    in_queue: bool,
) -> Markup {
    let base = &config.base_path;
    let reported_message = report
        .reported_channel_id
        .as_deref()
        .zip(report.reported_message_id.as_deref());
    html! {
        (section_card(Some("Actions"), None, None, html! {
            div class="flex flex-col gap-3" {
                @if report.status == 0 {
                    (resolve_report_form(base, auth.acls(), report, csrf_token, in_queue))
                }
                @if let Some(reported_id) = take_action_subject(report) {
                    @if can_take_action(auth.acls()) {
                        (nav_link(
                            &take_action_href(base, reported_id, Some(&report.report_id), reported_message),
                            "Take action",
                        ))
                    }
                    @if can_offer_support(auth.acls()) {
                        (nav_link(
                            &support_href(base, &SupportOrigin {
                                user_id: reported_id,
                                report_id: Some(&report.report_id),
                                message: reported_message,
                            }),
                            "Offer support",
                        ))
                    }
                    (nav_link(&format!("{base}/users/{reported_id}"), "View Reported User"))
                }
                @if report.report_type == 2 {
                    @if let Some(ref guild_id) = report.reported_guild_id {
                        (nav_link(&format!("{base}/guilds/{guild_id}"), "View Reported Guild"))
                    }
                }
                @if let Some(ref reporter_id) = report.reporter_id {
                    (nav_link(&format!("{base}/users/{reporter_id}"), "View Reporter"))
                }
                @if report.report_type == 1 {
                    @if let Some(ref channel_id) = report.mutual_dm_channel_id {
                        (nav_link(&message_lookup_href(base, channel_id, None), "View Mutual DM Channel"))
                    }
                }
            }
        }))
    }
}

const MEMBER_PROFILE_FIELDS: [(&str, &str); 5] = [
    ("nick", "Nickname"),
    ("avatar", "Avatar"),
    ("banner", "Banner"),
    ("bio", "Bio"),
    ("pronouns", "Pronouns"),
];

fn clear_member_fields_card(
    config: &AdminConfig,
    auth: &AuthContext,
    report: &ReportEntry,
    csrf_token: &str,
) -> Markup {
    let (Some(user_id), Some(guild_id)) = (
        take_action_subject(report),
        report.reported_guild_id.as_deref(),
    ) else {
        return html! {};
    };
    if !has_acl(auth, acl::USER_UPDATE_PROFILE) {
        return html! {};
    }
    let action_url = format!(
        "{}/users/{user_id}?action=clear_member_fields",
        config.base_path
    );
    let report_ids = [report.report_id.clone()];
    html! {
        (section_card(
            Some("Clear community profile"),
            Some("Clears this user's nickname and profile in the reported community only."),
            None,
            html! {
                form method="post"
                    action=(&action_url)
                    hx-post=(&action_url)
                    hx-target="#flash-container"
                    hx-swap="none"
                    hx-push-url="false"
                    data-admin-refresh-on-success="#report-detail" {
                    (csrf_input(csrf_token))
                    input type="hidden" name="guild_id" value=(guild_id);
                    div class="space-y-4" {
                        div class="grid grid-cols-2 gap-3" {
                            @for (value, label) in MEMBER_PROFILE_FIELDS {
                                (Checkbox {
                                    name: "fields[]",
                                    value,
                                    label,
                                    checked: false,
                                    enabled: true,
                                }.render())
                            }
                        }
                        (basis_fields(&BasisFields {
                            decision: DecisionFields {
                                id_prefix: "clear-member-fields",
                                kind: EnforcementKindType::ProfileReset,
                                report_ids: &report_ids,
                                messages: Some(&[]),
                                user_flags: None,
                                allow_restricted: true,
                            },
                            choices: &[
                                ("enforcement", "A rule was broken"),
                                ("holder_request", "The account holder asked"),
                                ("housekeeping", "Housekeeping"),
                            ],
                            plain_note_help: "Staff only. Saved in the audit log.",
                            enforcement_extra: html! {
                                p class=(FIELD_HELP_CLASS) {
                                    "The current values are saved as evidence before they are cleared. The cleared fields are the facts, so evidence and a note to the user are optional."
                                }
                            },
                        }))
                        (form_actions(html! {
                            (submit_button("Clear selected fields"))
                        }))
                    }
                }
            },
        ))
    }
}

fn custom_status_card(
    config: &AdminConfig,
    auth: &AuthContext,
    report: &ReportEntry,
    live: &LiveProfile,
    csrf_token: &str,
) -> Markup {
    let Some(user_id) = custom_status_subject(report) else {
        return html! {};
    };
    if !has_acl(auth, acl::USER_LOOKUP) {
        return html! {};
    }
    let action_url = format!(
        "{}/users/{user_id}?action=clear_custom_status",
        config.base_path
    );
    let report_ids = [report.report_id.clone()];
    html! {
        div id=(CUSTOM_STATUS_ID) {
            (section_card(
                Some("Custom status"),
                Some("Read from the account when this page loaded. It can differ from the snapshot taken with the report."),
                None,
                custom_status_body(live.custom_status.as_ref(), &CustomStatusForm {
                    action_url: &action_url,
                    csrf_token,
                    report_ids: &report_ids,
                    user_flags: live.user.as_ref().map(|user| user.flags),
                    can_clear: has_acl(auth, acl::USER_UPDATE_PROFILE),
                }),
            ))
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum ResolutionChoice {
    Actioned,
    NoViolation,
    SupportOffered,
    Duplicate,
}

impl ResolutionChoice {
    const ALL: [Self; 4] = [
        Self::Actioned,
        Self::NoViolation,
        Self::SupportOffered,
        Self::Duplicate,
    ];

    pub fn value(self) -> &'static str {
        match self {
            Self::Actioned => "actioned",
            Self::NoViolation => "no_violation",
            Self::SupportOffered => "support_offered",
            Self::Duplicate => "duplicate",
        }
    }

    pub fn label(self) -> &'static str {
        match self {
            Self::Actioned => "Action taken",
            Self::NoViolation => "No violation",
            Self::SupportOffered => "Support offered",
            Self::Duplicate => "Duplicate",
        }
    }

    pub fn resolution(self) -> UpdateReportRequestResolution {
        match self {
            Self::Actioned => UpdateReportRequestResolution::Actioned,
            Self::NoViolation | Self::SupportOffered => UpdateReportRequestResolution::NoViolation,
            Self::Duplicate => UpdateReportRequestResolution::Duplicate,
        }
    }
}

pub fn resolution_choice(value: Option<&str>) -> Option<ResolutionChoice> {
    let value = value?.trim();
    ResolutionChoice::ALL
        .into_iter()
        .find(|choice| choice.value() == value)
}

fn resolve_report_form(
    base: &str,
    admin_acls: &[String],
    report: &ReportEntry,
    csrf_token: &str,
    in_queue: bool,
) -> Markup {
    html! {
        form method="post" action={(base) "/reports/" (report.report_id) "/resolve"} class="flex flex-col gap-3"
            data-admin-refresh-on-success="#report-detail" {
            (csrf_input(csrf_token))
            @if in_queue {
                input type="hidden" name="queue" value="1";
            }
            (resolve_fields("", offers_support(admin_acls, &[report])))
            button type="submit"
                class="inline-flex w-full items-center justify-center gap-2 \
                       font-medium rounded-lg bg-neutral-900 text-white \
                       px-4 py-2 text-sm" {
                "Resolve report"
            }
        }
    }
}

pub(crate) fn offers_support(admin_acls: &[String], reports: &[&ReportEntry]) -> bool {
    can_offer_support(admin_acls)
        && reports.iter().all(|report| {
            report.report_type != 2
                && !matches!(
                    report.category.as_deref(),
                    Some("child_safety" | "underage_user")
                )
                && (report.reason.as_deref() == Some("wellbeing_concern")
                    || report.reason_highest_priority != Some(true))
        })
}

pub(crate) fn resolve_fields(id_prefix: &str, offers_support: bool) -> Markup {
    let id = |name: &str| format!("{id_prefix}{name}");
    html! {
        label for=(id("resolution")) class=(FORM_LABEL_CLASS) { "Resolution" }
        div class="relative" {
            select id=(id("resolution")) name="resolution" required
                class={(FORM_CONTROL_CLASS) " h-8 appearance-none px-3 py-1.5 pr-10"} {
                option value="" selected disabled { "Choose one" }
                @for choice in ResolutionChoice::ALL {
                    @if offers_support || choice != ResolutionChoice::SupportOffered {
                        option value=(choice.value()) { (choice.label()) }
                    }
                }
            }
            (select_chevron())
        }
        fieldset class="flex flex-col gap-3" data-show-for-resolution="actioned" hidden disabled {
            label for=(id("outcome")) class=(FORM_LABEL_CLASS) { "Outcome" }
            div class="relative" {
                select id=(id("outcome")) name="outcome" required
                    class={(FORM_CONTROL_CLASS) " h-8 appearance-none px-3 py-1.5 pr-10"} {
                    option value="" selected disabled { "Choose one" }
                    @for outcome in ACTIONED_OUTCOMES {
                        option value=(outcome) { (report_outcome_label(outcome).unwrap_or(outcome)) }
                    }
                }
                (select_chevron())
            }
            p class="text-neutral-500 text-xs" {
                "What happened to the reported content or account. The reporter is told it. Warning given and other action taken tell them we acted but not how."
            }
        }
        @if offers_support {
            p class="text-neutral-500 text-xs" data-show-for-resolution="support_offered" hidden {
                "Use this within a day of sending them a support message with Offer support. Nothing is removed, and the reporter is told our team sent them support resources."
            }
        }
        fieldset class="flex flex-col gap-3" data-show-for-resolution="duplicate" hidden disabled {
            label for=(id("duplicate_of")) class=(FORM_LABEL_CLASS) { "Duplicate of" }
            input type="text" id=(id("duplicate_of")) name="duplicate_of" required
                placeholder="Report ID or link" class={(FORM_CONTROL_CLASS) " h-8 px-3 py-1.5"};
            p class="text-neutral-500 text-xs" {
                "The report this one repeats, open or resolved. Paste its Report ID or its link. The reporter is told its outcome, or nothing while it is still open."
            }
        }
        label for=(id("public_comment")) class=(FORM_LABEL_CLASS) {
            "Public comment to the reporter (optional)"
        }
        textarea id=(id("public_comment")) name="public_comment" rows="3" maxlength="512"
            class={(FORM_CONTROL_CLASS) " px-3 py-2"} {}
        (opt_out_checkbox("notify_reporter", "Include the public comment in the reporter notice"))
        p class="text-neutral-500 text-xs" data-resolve-notice-help="" {
            "The reporter is told the outcome, unless their account is gone or was barred from reporting when they filed it. \
             When unticked, the comment is not sent or shown on the report. It is only kept in the audit log."
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum SnapshotChange {
    Same,
    Changed,
    Unknown,
}

fn non_empty(value: Option<&str>) -> Option<&str> {
    value.filter(|value| !value.trim().is_empty())
}

fn compare_text(snapshot: Option<&str>, live: Option<Option<&str>>) -> SnapshotChange {
    match live {
        None => SnapshotChange::Unknown,
        Some(live) if non_empty(snapshot) == non_empty(live) => SnapshotChange::Same,
        Some(_) => SnapshotChange::Changed,
    }
}

fn compare_asset(
    snapshot: Option<&ReportProfileSnapshotAsset>,
    live: Option<Option<&str>>,
) -> SnapshotChange {
    compare_text(snapshot.map(|asset| asset.hash.as_str()), live)
}

fn padded_discriminator(value: Option<&str>) -> Option<String> {
    non_empty(value).map(|value| format!("{value:0>4}"))
}

fn snapshot_tag(
    username: Option<&str>,
    discriminator: Option<&str>,
    is_bot: bool,
) -> Option<String> {
    let username = non_empty(username)?;
    Some(match padded_discriminator(discriminator) {
        Some(discriminator) => user_tag(username, &discriminator, is_bot),
        None => username.to_owned(),
    })
}

fn snapshot_row(key: &str, label: &str, change: SnapshotChange, value: Markup) -> Markup {
    let changed = change == SnapshotChange::Changed;
    html! {
        div class="flex min-w-0 flex-col gap-1" data-snapshot-field=(key) data-snapshot-changed[changed] {
            p class="flex flex-wrap items-center gap-2 text-gray-500 text-xs" {
                (label)
                @if changed {
                    (badge("Changed since the report", BadgeVariant::Warning))
                }
            }
            (value)
        }
    }
}

fn snapshot_text(value: Option<&str>) -> Markup {
    match non_empty(value) {
        Some(value) => html! {
            p class="whitespace-pre-wrap break-words text-gray-900 text-sm" { (value) }
        },
        None => html! {
            p class="text-neutral-500 text-sm italic" { "Not set" }
        },
    }
}

fn snapshot_image(asset: Option<&ReportProfileSnapshotAsset>, alt: &str, wide: bool) -> Markup {
    let Some(asset) = asset else {
        return snapshot_text(None);
    };
    let image_class = if wide {
        "h-16 w-40 rounded-md border border-neutral-200 object-cover"
    } else {
        "h-16 w-16 rounded-full border border-neutral-200 object-cover"
    };
    html! {
        div class="flex flex-col gap-1" {
            @if let Some(url) = asset.url.as_deref() {
                a href=(url) target="_blank" rel="noopener noreferrer" class="w-fit" {
                    img src=(url) alt=(alt) class=(image_class) loading="lazy";
                }
            } @else {
                p class="text-amber-800 text-sm" data-snapshot-image-missing="" {
                    "Not preserved in the report"
                }
            }
            span class="break-all font-mono text-neutral-500 text-xs" { (asset.hash) }
        }
    }
}

fn snapshot_group(title: &str, note: Option<&str>, rows: Markup) -> Markup {
    html! {
        div class="space-y-3" {
            div class="space-y-1" {
                h3 class="font-semibold text-neutral-900 text-sm" { (title) }
                @if let Some(note) = note {
                    p class="text-neutral-500 text-xs" { (note) }
                }
            }
            div class="grid grid-cols-1 gap-4 sm:grid-cols-2" { (rows) }
        }
    }
}

pub(crate) fn profile_snapshot_section(
    config: &AdminConfig,
    report: &ReportEntry,
    live: &LiveProfile,
    title: &str,
) -> Markup {
    let Some(snapshot) = report.reported_profile_snapshot.as_ref() else {
        return html! {};
    };
    if snapshot.user.is_none() && snapshot.member.is_none() && snapshot.guild.is_none() {
        return html! {};
    }
    let description = snapshot
        .captured_at
        .as_deref()
        .map(|captured| {
            format!(
                "Captured {}. Fields marked as changed differ from the live profile. Image links expire after 5 minutes. Reload the page for new ones.",
                format_admin_timestamp(captured)
            )
        })
        .unwrap_or_else(|| {
            "Fields marked as changed differ from the live profile. Image links expire after 5 minutes. Reload the page for new ones.".to_owned()
        });
    html! {
        (section_card(Some(title), Some(&description), None, html! {
            div class="space-y-6" data-report-profile-snapshot="" {
                (snapshot_user_group(config, snapshot, live))
                (snapshot_member_group(snapshot))
                (snapshot_guild_group(config, snapshot, live))
            }
        }))
    }
}

fn snapshot_user_group(
    config: &AdminConfig,
    snapshot: &ReportProfileSnapshot,
    live: &LiveProfile,
) -> Markup {
    let Some(user) = snapshot.user.as_ref() else {
        return html! {};
    };
    let base = &config.base_path;
    let live_user = live.user.as_ref().filter(|live| live.id == user.id);
    let closed = non_empty(user.username.as_deref()).is_none();
    let note = if closed {
        Some("The account was closed when the report was filed, so only its ID was kept.")
    } else if live_user.is_none() {
        Some("The live account could not be loaded, so changes are not marked.")
    } else {
        None
    };
    let is_bot = live_user.is_some_and(|live| live.bot);
    let tag = snapshot_tag(
        user.username.as_deref(),
        user.discriminator.as_deref(),
        is_bot,
    );
    let tag_change = match live_user {
        None => SnapshotChange::Unknown,
        Some(live) => {
            let live_tag = snapshot_tag(Some(&live.username), Some(&live.discriminator), is_bot);
            if live_tag == tag {
                SnapshotChange::Same
            } else {
                SnapshotChange::Changed
            }
        }
    };
    let field = |value: fn(&AdminUser) -> Option<&str>| live_user.map(value);
    html! {
        (snapshot_group("Account", note, html! {
            (data_field_link_mono("Account ID", &format!("{base}/users/{}", user.id), &user.id))
            @if !closed {
                (snapshot_row("user.username", "Username", tag_change, snapshot_text(tag.as_deref())))
                (snapshot_row(
                    "user.global_name",
                    "Display Name",
                    compare_text(user.global_name.as_deref(), field(|live| live.global_name.as_deref())),
                    snapshot_text(user.global_name.as_deref()),
                ))
                (snapshot_row(
                    "user.pronouns",
                    "Pronouns",
                    compare_text(user.pronouns.as_deref(), field(|live| live.pronouns.as_deref())),
                    snapshot_text(user.pronouns.as_deref()),
                ))
                (snapshot_row(
                    "user.bio",
                    "Bio",
                    compare_text(user.bio.as_deref(), field(|live| live.bio.as_deref())),
                    snapshot_text(user.bio.as_deref()),
                ))
                (snapshot_row(
                    "user.custom_status",
                    "Custom Status",
                    SnapshotChange::Unknown,
                    snapshot_text(user.custom_status.as_deref()),
                ))
                (snapshot_row(
                    "user.avatar",
                    "Avatar",
                    compare_asset(user.avatar.as_ref(), field(|live| live.avatar.as_deref())),
                    snapshot_image(user.avatar.as_ref(), "Avatar at report time", false),
                ))
                (snapshot_row(
                    "user.banner",
                    "Banner",
                    compare_asset(user.banner.as_ref(), field(|live| live.banner.as_deref())),
                    snapshot_image(user.banner.as_ref(), "Banner at report time", true),
                ))
            }
        }))
    }
}

fn snapshot_member_group(snapshot: &ReportProfileSnapshot) -> Markup {
    let Some(member) = snapshot.member.as_ref() else {
        return html! {};
    };
    let unknown = SnapshotChange::Unknown;
    html! {
        (snapshot_group(
            "Community Profile",
            Some("The community profile is not compared with the live one."),
            html! {
                (data_field_mono("Community ID", &member.guild_id))
                (snapshot_row("member.nick", "Nickname", unknown, snapshot_text(member.nick.as_deref())))
                (snapshot_row("member.pronouns", "Pronouns", unknown, snapshot_text(member.pronouns.as_deref())))
                (snapshot_row("member.bio", "Bio", unknown, snapshot_text(member.bio.as_deref())))
                (snapshot_row(
                    "member.joined_at",
                    "Joined",
                    unknown,
                    snapshot_text(member.joined_at.as_deref().map(format_admin_timestamp).as_deref()),
                ))
                (snapshot_row(
                    "member.avatar",
                    "Avatar",
                    unknown,
                    snapshot_image(member.avatar.as_ref(), "Community avatar at report time", false),
                ))
                (snapshot_row(
                    "member.banner",
                    "Banner",
                    unknown,
                    snapshot_image(member.banner.as_ref(), "Community banner at report time", true),
                ))
            },
        ))
    }
}

fn snapshot_guild_group(
    config: &AdminConfig,
    snapshot: &ReportProfileSnapshot,
    live: &LiveProfile,
) -> Markup {
    let Some(guild) = snapshot.guild.as_ref() else {
        return html! {};
    };
    let base = &config.base_path;
    let live_guild = live.guild.as_ref().filter(|live| live.id == guild.id);
    let note = live_guild
        .is_none()
        .then_some("The live community could not be loaded, so changes are not marked.");
    let field = |value: fn(&GuildDetailInfo) -> Option<&str>| live_guild.map(value);
    html! {
        (snapshot_group("Community", note, html! {
            (data_field_link_mono("Community ID", &format!("{base}/guilds/{}", guild.id), &guild.id))
            (snapshot_row(
                "guild.name",
                "Name",
                compare_text(guild.name.as_deref(), field(|live| Some(live.name.as_str()))),
                snapshot_text(guild.name.as_deref()),
            ))
            (snapshot_row(
                "guild.vanity_url_code",
                "Vanity URL",
                compare_text(guild.vanity_url_code.as_deref(), field(|live| live.vanity_url_code.as_deref())),
                snapshot_text(guild.vanity_url_code.as_deref()),
            ))
            (snapshot_row(
                "guild.icon",
                "Icon",
                compare_asset(guild.icon.as_ref(), field(|live| live.icon.as_deref())),
                snapshot_image(guild.icon.as_ref(), "Icon at report time", false),
            ))
            (snapshot_row(
                "guild.banner",
                "Banner",
                compare_asset(guild.banner.as_ref(), field(|live| live.banner.as_deref())),
                snapshot_image(guild.banner.as_ref(), "Banner at report time", true),
            ))
            (snapshot_row(
                "guild.splash",
                "Invite Splash",
                compare_asset(guild.splash.as_ref(), field(|live| live.splash.as_deref())),
                snapshot_image(guild.splash.as_ref(), "Invite splash at report time", true),
            ))
        }))
    }
}

fn notes_card(
    config: &AdminConfig,
    auth: &AuthContext,
    report: &ReportEntry,
    note_authors: &[AdminUser],
    csrf_token: &str,
) -> Markup {
    let base = &config.base_path;
    let notes: Vec<StaffNote> = report
        .notes
        .iter()
        .map(|note| StaffNote {
            note_id: &note.note_id,
            author: user_link(base, note_authors, &note.author_id),
            body: &note.body,
            created_at: &note.created_at,
        })
        .collect();
    staff_notes_section(
        &notes,
        has_acl(auth, acl::REPORT_RESOLVE).then(|| StaffNoteForm {
            action: format!("{base}/reports/{}/notes", report.report_id),
            refresh_target: "#report-detail",
            field_id: format!("note-{}", report.report_id),
            help: "Staff only. Never shown to the reporter or the reported account. Notes cannot be changed and are deleted with the report.",
            csrf_token,
        }),
    )
}

fn legal_hold_card(
    config: &AdminConfig,
    auth: &AuthContext,
    report: &ReportEntry,
    csrf_token: &str,
) -> Markup {
    let base = &config.base_path;
    let action = format!("{base}/reports/{}/legal-hold", report.report_id);
    let held = non_empty(report.legal_hold_until.as_deref());
    let ended = held.is_some_and(legal_hold_has_ended);
    let state = match (held, ended) {
        (None, _) => "none",
        (Some(_), true) => "ended",
        (Some(_), false) => "active",
    };
    let can_edit = has_acl(auth, acl::REPORT_RESOLVE);
    html! {
        (section_card(Some("Legal Hold"), None, None, html! {
            div class="flex flex-col gap-3" data-report-legal-hold=(state) {
                @if let Some(until) = held {
                    p class="text-neutral-700 text-sm" {
                        span class="font-medium" { @if ended { "Hold ended: " } @else { "Held until: " } }
                        span data-report-legal-hold-until=(until) { (format_admin_timestamp(until)) }
                    }
                    @if ended {
                        p class="text-neutral-500 text-sm" {
                            "The report is no longer held and is deleted when its retention period ends."
                        }
                    }
                    @if let Some(reason) = non_empty(report.legal_hold_reason.as_deref()) {
                        p class="whitespace-pre-wrap break-words text-neutral-700 text-sm" data-report-legal-hold-reason="" {
                            span class="font-medium" { "Reason: " }
                            (reason)
                        }
                    }
                } @else {
                    p class="text-neutral-500 text-sm" {
                        "No hold. The report and its stored evidence are deleted when its retention period ends."
                    }
                }
                @if can_edit {
                    form method="post" action=(action) class="flex flex-col gap-3" data-legal-hold-form="set"
                        data-admin-refresh-on-success="#report-detail" {
                        (csrf_input(csrf_token))
                        label for="legal_hold_until" class=(FORM_LABEL_CLASS) { "Hold until" }
                        input type="date" id="legal_hold_until" name="legal_hold_until" required
                            class={(FORM_CONTROL_CLASS) " h-8 px-3 py-1.5"};
                        p class="text-neutral-500 text-xs" { "The hold ends at the end of that day, UTC." }
                        label for="legal_hold_reason" class=(FORM_LABEL_CLASS) { "Hold reason" }
                        textarea id="legal_hold_reason" name="legal_hold_reason" rows="2" maxlength="512" required
                            class={(FORM_CONTROL_CLASS) " px-3 py-2"} {}
                        button type="submit"
                            class="inline-flex w-full items-center justify-center gap-2 \
                                   font-medium rounded-lg bg-neutral-900 text-white \
                                   px-4 py-2 text-sm" {
                            @if state == "active" { "Update Hold" } @else { "Place Hold" }
                        }
                    }
                    @if held.is_some() {
                        form method="post" action=(action) data-legal-hold-form="clear"
                            data-admin-refresh-on-success="#report-detail" {
                            (csrf_input(csrf_token))
                            input type="hidden" name="clear" value="1";
                            button type="submit"
                                class="inline-flex w-full items-center justify-center gap-2 \
                                       rounded-lg border border-neutral-300 bg-white \
                                       px-4 py-2 font-medium text-neutral-700 text-sm \
                                       hover:bg-neutral-50" {
                                "Clear Hold"
                            }
                        }
                    }
                }
            }
        }))
    }
}

pub const DELETE_REPORT_CONFIRMATION: &str =
    "I understand this permanently deletes the report and its stored evidence";

fn delete_report_card(
    config: &AdminConfig,
    auth: &AuthContext,
    report: &ReportEntry,
    csrf_token: &str,
) -> Markup {
    if !has_acl(auth, acl::REPORT_DELETE) {
        return html! {};
    }
    let base = &config.base_path;
    let held = non_empty(report.legal_hold_until.as_deref())
        .is_some_and(|until| !legal_hold_has_ended(until));
    html! {
        (section_card(Some("Delete Report"), None, None, html! {
            div class="flex flex-col gap-3" data-report-delete=(if held { "held" } else { "available" }) {
                p class="text-neutral-500 text-sm" {
                    "Deletes the report now, with its message context, profile snapshot, notes, stored evidence and search entry. \
                     Evidence that another report uses is kept. This cannot be undone."
                }
                @if held {
                    p class="text-neutral-700 text-sm" {
                        "The report is under a legal hold. Clear the hold to delete it."
                    }
                } @else {
                    form method="post" action={(base) "/reports/" (report.report_id) "/delete"}
                        class="flex flex-col gap-3" data-report-delete-form="" {
                        (csrf_input(csrf_token))
                        label for="delete_audit_log_reason" class=(FORM_LABEL_CLASS) {
                            "Audit log reason (optional)"
                        }
                        input type="text" id="delete_audit_log_reason" name="audit_log_reason" maxlength="512"
                            placeholder="Why this report is being deleted"
                            class={(FORM_CONTROL_CLASS) " h-8 px-3 py-1.5"};
                        (Checkbox {
                            name: "confirm",
                            value: "true",
                            label: DELETE_REPORT_CONFIRMATION,
                            checked: false,
                            enabled: true,
                        }.render())
                        (danger_button("Delete Report"))
                    }
                }
            }
        }))
    }
}

fn legal_hold_has_ended(until: &str) -> bool {
    time::OffsetDateTime::parse(until, &time::format_description::well_known::Rfc3339)
        .is_ok_and(|until| until <= time::OffsetDateTime::now_utc())
}

fn nav_link(href: &str, label: &str) -> Markup {
    html! {
        a href=(href)
            class="label rounded-lg border border-neutral-300 bg-white px-3 py-2 \
                   text-neutral-700 text-center text-sm transition-colors \
                   hover:bg-neutral-50 block" {
            (label)
        }
    }
}

pub(crate) fn report_message_context(
    config: &AdminConfig,
    report: &ReportEntry,
    take_action: bool,
    around: Option<usize>,
) -> Option<Markup> {
    let values = report.message_context.as_ref()?;
    if report.report_type != 0 || values.is_empty() {
        return None;
    }
    let mut messages = ordered_messages(values);
    if let Some(around) = around
        && let Some(index) = messages
            .iter()
            .position(|message| Some(message.id.as_str()) == report.reported_message_id.as_deref())
    {
        let end = (index + around + 1).min(messages.len());
        messages = messages.drain(index.saturating_sub(around)..end).collect();
    }
    if messages.is_empty() {
        return None;
    }
    Some(message_list(
        config,
        &config.base_path,
        &messages,
        false,
        report.reported_message_id.as_deref(),
        take_action
            .then_some(report.reported_user_id.as_deref())
            .flatten()
            .map(|user_id| TakeAction {
                author_id: Some(user_id),
                report_id: Some(&report.report_id),
            })
            .as_ref(),
    ))
}

fn message_context_section(
    config: &AdminConfig,
    report: &ReportEntry,
    take_action: bool,
) -> Markup {
    let Some(messages) = report_message_context(config, report, take_action, None) else {
        return html! {};
    };
    html! {
        div class="overflow-hidden rounded-lg border border-neutral-200 bg-white" {
            div class="px-4 pt-4 pb-2 sm:px-6 sm:pt-6" {
                h2 class="font-semibold text-base text-neutral-900" { "Message Context" }
                p class="mt-1 text-neutral-500 text-sm" {
                    "Attachment links expire after 5 minutes. Reload the page for new ones."
                }
            }
            div class="py-2" {
                (messages)
            }
        }
    }
}

#[derive(Clone, Copy)]
pub struct ReportDetailView {
    pub is_htmx: bool,
    pub in_queue: bool,
}

pub fn report_detail_page(
    config: &AdminConfig,
    auth: &AuthContext,
    report: &ReportEntry,
    live: &LiveProfile,
    note_authors: &[AdminUser],
    csrf_token: &str,
    view: ReportDetailView,
) -> Markup {
    let ReportDetailView { is_htmx, in_queue } = view;
    let base = &config.base_path;
    let content = html! {
        div id="report-detail" class="space-y-6" {
            (page_header_with_back(
                "Report Details",
                None,
                &format!("{base}/reports"),
                Some("Back to Reports"),
            ))
            (review_claim_notice(auth, report))
            div class="grid grid-cols-1 gap-6 lg:grid-cols-3" {
            div class="space-y-6 lg:col-span-2" {
                (basic_info_section(config, report, has_acl(auth, acl::REPORT_VIEW_REPORTER_PII)))
                (report_answers_section(report))
                (reported_entity_section(config, report))
                (profile_snapshot_section(config, report, live, "At Report Time"))
                (message_context_section(config, report, can_take_action(auth.acls())))
                (additional_info_section(report))
                (notes_card(config, auth, report, note_authors, csrf_token))
            }
            div class="space-y-6" {
                @if in_queue {
                    (queue_card(base, report, csrf_token))
                }
                (quick_actions(config, auth, report, csrf_token, in_queue))
                (status_card(config, report))
                (actions_card(config, auth, report, csrf_token, in_queue))
                (custom_status_card(config, auth, report, live, csrf_token))
                (clear_member_fields_card(config, auth, report, csrf_token))
                (legal_hold_card(config, auth, report, csrf_token))
                (delete_report_card(config, auth, report, csrf_token))
            }
        }
        }
    };
    if is_htmx {
        content
    } else {
        admin_layout(config, auth, "Report Details", "reports", None, content)
    }
}

pub fn report_detail_fragment(config: &AdminConfig, report: &ReportEntry) -> Markup {
    let base = &config.base_path;
    html! {
        div data-report-fragment="" class="space-y-4" {
            (basic_info_section(config, report, false))
            (report_answers_section(report))
            (reported_entity_section(config, report))
            (message_context_section(config, report, false))
            (additional_info_section(report))
            a href={(base) "/reports/" (&report.report_id)}
                class="inline-flex min-h-[44px] w-full items-center justify-center \
                       rounded-lg bg-neutral-900 px-4 py-2 font-medium text-sm \
                       text-white transition-colors hover:bg-neutral-800" {
                "Open full report"
            }
        }
    }
}
