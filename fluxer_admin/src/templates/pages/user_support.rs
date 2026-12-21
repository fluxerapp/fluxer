// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::{
    api::{
        generated::types::{
            SupportCountrySourceSchema, SupportResourcesBlockedReasonSchema,
            SupportResourcesReasonSchema, SupportResourcesResponse,
            SupportResourcesResponseHelplinesItem, SupportResourcesResponseHelplinesItemAudience,
            SupportResourcesResponseHelplinesItemOpen, SupportResourcesResponseOpenReportsItem,
            SupportTopicSchema,
        },
        support_resources::UNKNOWN_COUNTRY,
    },
    templates::components::{
        form::{
            BUTTON_BASE_CLASS, FORM_SELECT_CLASS, FORM_TEXTAREA_CLASS, PRIMARY_BUTTON_CLASS,
            SECONDARY_BUTTON_CLASS, select_chevron,
        },
        page_container::page_header_with_back,
        section_card::section_card,
        support::{SupportOrigin, support_href},
    },
    utils::{
        display_names::{COUNTRY_NAMES, LANGUAGE_NAMES, country_name},
        plural::{count_noun, group_digits},
        timestamps::{format_admin_unix_timestamp, format_age},
    },
};
use maud::{Markup, PreEscaped, html};

pub const CONTENT_LIMIT: usize = 4000;

pub const TOPICS: &[(SupportTopicSchema, &str)] = &[
    (SupportTopicSchema::SuicideSelfHarm, "Suicide and self-harm"),
    (SupportTopicSchema::MentalHealth, "Mental health"),
    (SupportTopicSchema::EatingDisorders, "Eating disorders"),
    (SupportTopicSchema::Abuse, "Abuse and domestic violence"),
    (
        SupportTopicSchema::ChildExploitation,
        "Child sexual exploitation",
    ),
    (SupportTopicSchema::SubstanceUse, "Drugs and alcohol"),
];

const REASONS: &[(SupportResourcesReasonSchema, &str)] = &[
    (
        SupportResourcesReasonSchema::Concern,
        "Someone was worried about them",
    ),
    (
        SupportResourcesReasonSchema::CheckIn,
        "The team is checking in",
    ),
];

const CHECKMARK_SVG: &str = r#"<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 256 256" style="stroke-width:32"><polyline points="40 144 96 200 224 72" fill="none" stroke="currentColor" stroke-linecap="round" stroke-linejoin="round"/></svg>"#;

const LABEL_CLASS: &str = "font-medium text-neutral-700 text-sm";
const HINT_CLASS: &str = "text-xs text-neutral-500";
const FIELD_ERROR_CLASS: &str = "text-xs text-red-600";
const SEND_UNKNOWN_RELOAD: &str = "Couldn't confirm whether the message was sent. Reload the page and check for a recent support message before you send it again.";

pub const USER_SUPPORT_SCRIPT: &str = r#"(function () {
	if (window.__fluxerSupportPage) return;
	window.__fluxerSupportPage = true;
	function optionsForm(element) {
		return element instanceof Element ? element.closest('form[data-support-options]') : null;
	}
	function messageEdited() {
		var content = document.getElementById('support-content');
		return !!content && (content.hasAttribute('data-edited') || content.value !== content.defaultValue);
	}
	document.addEventListener('change', function (event) {
		if (!optionsForm(event.target)) return;
		var stale = document.getElementById('support-options-stale');
		if (stale) stale.textContent = stale.getAttribute('data-message');
		var send = document.querySelector('[data-support-submit]');
		if (send) send.setAttribute('aria-disabled', 'true');
	});
	document.addEventListener('submit', function (event) {
		var form = event.target;
		if (!(form instanceof HTMLFormElement) || !form.hasAttribute('data-support-send')) return;
		var send = form.querySelector('[data-support-submit]');
		if (send && send.getAttribute('aria-disabled') === 'true') {
			event.preventDefault();
			event.stopPropagation();
		}
	}, true);
	document.addEventListener('submit', function (event) {
		var form = event.target;
		if (!(form instanceof HTMLFormElement) || !form.hasAttribute('data-support-options')) return;
		if (messageEdited() && !window.confirm('Rebuilding replaces your edits to the message. Rebuild it?')) {
			event.preventDefault();
			event.stopPropagation();
		}
	}, true);
	document.addEventListener('submit', function (event) {
		var form = event.target;
		if (!(form instanceof HTMLFormElement)) return;
		if (form.hasAttribute('data-support-options')) {
			var rebuild = form.querySelector('[data-support-rebuild]');
			if (rebuild) {
				rebuild.setAttribute('aria-busy', 'true');
				rebuild.classList.add('opacity-60', 'cursor-wait');
			}
			var content = document.getElementById('support-content');
			if (content) content.disabled = true;
		}
		if (form.hasAttribute('data-support-send')) {
			var send = form.querySelector('[data-support-submit]');
			if (send) {
				send.setAttribute('aria-busy', 'true');
				send.classList.add('opacity-60', 'cursor-wait');
			}
		}
	});
	var pendingToast = null;
	document.addEventListener('htmx:afterRequest', function (event) {
		var detail = event.detail || {};
		var elt = detail.elt;
		var xhr = detail.xhr;
		var form = xhr && elt instanceof Element ? elt.closest('form[data-support-send]') : null;
		if (!form) return;
		if (xhr.getResponseHeader('HX-Location')) {
			try {
				pendingToast = JSON.parse(xhr.getResponseHeader('X-Fluxer-Admin-Toast') || 'null');
			} catch (error) {
				pendingToast = null;
			}
			return;
		}
		if (detail.successful) return;
		var send = form.querySelector('[data-support-submit]');
		if (send) {
			send.removeAttribute('aria-busy');
			send.classList.remove('opacity-60', 'cursor-wait');
		}
		if (xhr.status !== 0 && xhr.status < 500) return;
		if (send) send.setAttribute('aria-disabled', 'true');
		var unknown = document.getElementById('support-send-unknown');
		if (!unknown) return;
		var message = unknown.getAttribute('data-message');
		unknown.textContent = message;
		document.body.dispatchEvent(new CustomEvent('showFlash', {detail: {level: 'error', message: message}}));
	});
	document.addEventListener('htmx:afterSettle', function () {
		if (!pendingToast) return;
		var toast = pendingToast;
		pendingToast = null;
		document.body.dispatchEvent(new CustomEvent('showFlash', {detail: {level: toast.level, message: toast.message}}));
	});
	document.addEventListener('input', function (event) {
		var field = event.target;
		if (!(field instanceof HTMLTextAreaElement) || field.id !== 'support-content') return;
		var counter = document.getElementById('support-content-count');
		if (counter) counter.textContent = field.value.length.toLocaleString('en-GB') + ' of ' + field.maxLength.toLocaleString('en-GB') + ' characters';
	});
})();"#;

#[derive(Debug, Default, PartialEq, Eq)]
pub struct SendErrors {
    pub summary: Option<String>,
    pub content: Option<String>,
    pub helplines: Option<String>,
    pub reports: Option<String>,
}

impl SendErrors {
    pub fn is_empty(&self) -> bool {
        self.summary.is_none()
            && self.content.is_none()
            && self.helplines.is_none()
            && self.reports.is_none()
    }
}

pub struct SupportDraft {
    pub content: String,
    pub resolve_report_ids: Vec<String>,
}

pub struct UserSupportView<'a> {
    pub base: &'a str,
    pub origin: SupportOrigin<'a>,
    pub data: &'a SupportResourcesResponse,
    pub csrf_token: &'a str,
    pub can_close_reports: bool,
    pub now: i64,
    pub draft: Option<&'a SupportDraft>,
    pub errors: &'a SendErrors,
}

pub fn topic_label(topic: SupportTopicSchema) -> &'static str {
    TOPICS
        .iter()
        .find(|(candidate, _)| *candidate == topic)
        .map_or("Support", |(_, label)| label)
}

fn closable_reports(
    data: &SupportResourcesResponse,
    can_close_reports: bool,
) -> Option<&[SupportResourcesResponseOpenReportsItem]> {
    data.open_reports.as_deref().filter(|_| can_close_reports)
}

fn ticked_by_default(report: &SupportResourcesResponseOpenReportsItem) -> bool {
    report.wellbeing
}

fn concern_allowed(
    origin: &SupportOrigin<'_>,
    data: &SupportResourcesResponse,
    can_close_reports: bool,
) -> bool {
    origin.message.is_some()
        || closable_reports(data, can_close_reports).is_some_and(|reports| !reports.is_empty())
}

fn concern_by_default(
    origin: &SupportOrigin<'_>,
    data: &SupportResourcesResponse,
    can_close_reports: bool,
) -> bool {
    let origin_wellbeing = origin.message.is_some()
        && data.open_reports.as_deref().is_some_and(|reports| {
            reports.iter().any(|report| {
                report.wellbeing && origin.report_id == Some(report.report_id.as_str())
            })
        });
    origin_wellbeing
        || closable_reports(data, can_close_reports)
            .is_some_and(|reports| reports.iter().any(ticked_by_default))
}

pub fn fitting_reason(
    requested: Option<SupportResourcesReasonSchema>,
    origin: &SupportOrigin<'_>,
    data: &SupportResourcesResponse,
    can_close_reports: bool,
) -> SupportResourcesReasonSchema {
    let linked = has_message_origin(origin);
    let concern = match requested {
        Some(SupportResourcesReasonSchema::CheckIn) => false,
        Some(SupportResourcesReasonSchema::Concern) => {
            linked && concern_allowed(origin, data, can_close_reports)
        }
        None => linked && concern_by_default(origin, data, can_close_reports),
    };
    if concern {
        SupportResourcesReasonSchema::Concern
    } else {
        SupportResourcesReasonSchema::CheckIn
    }
}

pub fn blocked_notice(reason: SupportResourcesBlockedReasonSchema) -> Option<&'static str> {
    match reason {
        SupportResourcesBlockedReasonSchema::UserDeleted => Some("This account is deleted."),
        SupportResourcesBlockedReasonSchema::Bot => Some("Bots can't get support messages."),
        SupportResourcesBlockedReasonSchema::SystemDmsHidden => {
            Some("System messages are turned off on this instance.")
        }
        SupportResourcesBlockedReasonSchema::SystemUser => Some("This is the system account."),
        SupportResourcesBlockedReasonSchema::NoHelplines => None,
    }
}

fn source_hint(source: SupportCountrySourceSchema) -> &'static str {
    match source {
        SupportCountrySourceSchema::LastSignInIp => "From last sign-in location",
        SupportCountrySourceSchema::SessionIp => "From an active session",
        SupportCountrySourceSchema::Language => "From their language setting",
        SupportCountrySourceSchema::Unknown | SupportCountrySourceSchema::Staff => {
            "Couldn't work out their country"
        }
    }
}

pub fn country_hint(data: &SupportResourcesResponse) -> String {
    let detected = data.detected_country.country.as_deref();
    if detected == data.country.as_deref() {
        return source_hint(data.detected_country.source).to_owned();
    }
    match detected.map(|code| country_name(code).unwrap_or(code)) {
        Some(name) => format!(
            "Chosen by you. Detected {name}: {}.",
            source_hint(data.detected_country.source).to_lowercase()
        ),
        None => "Chosen by you. Couldn't work out their country.".to_owned(),
    }
}

pub fn back_link(base: &str, origin: &SupportOrigin<'_>) -> (String, &'static str) {
    if let Some(report_id) = origin.report_id {
        return (
            format!("{base}/reports/{}", urlencoding::encode(report_id)),
            "Back to report",
        );
    }
    if let Some((channel_id, message_id)) = origin.message {
        return (
            format!(
                "{base}/messages?channel_id={}&message_id={}",
                urlencoding::encode(channel_id),
                urlencoding::encode(message_id)
            ),
            "Back to message",
        );
    }
    (
        format!("{base}/users/{}", urlencoding::encode(origin.user_id)),
        "Back to user",
    )
}

pub fn country_value(country: Option<&str>) -> &str {
    country.unwrap_or(UNKNOWN_COUNTRY)
}

pub fn helplines_key(topic: SupportTopicSchema, country: Option<&str>) -> String {
    format!("{topic}:{}", country_value(country))
}

pub fn content_count(content: &str) -> String {
    format!(
        "{} of {} characters",
        group_digits(content.encode_utf16().count()),
        group_digits(CONTENT_LIMIT)
    )
}

fn has_message_origin(origin: &SupportOrigin<'_>) -> bool {
    origin.report_id.is_some() || origin.message.is_some()
}

fn origin_fields(origin: &SupportOrigin<'_>) -> Markup {
    html! {
        @if let Some(report_id) = origin.report_id {
            input type="hidden" name="report" value=(report_id);
        }
        @if let Some((channel_id, message_id)) = origin.message {
            input type="hidden" name="message" value={(channel_id) "/" (message_id)};
        }
    }
}

const CHILD_SAFETY_HINT: &str = "This message doesn't replace the child safety process. Handle the report and the content the usual way. Child safety reports can't be closed from here.";

fn topic_hint(topic: SupportTopicSchema) -> Option<(&'static str, &'static str)> {
    (topic == SupportTopicSchema::ChildExploitation)
        .then_some(("support-topic-hint", CHILD_SAFETY_HINT))
}

fn select_field(
    id: &str,
    label: &str,
    hint: Option<(&str, &str)>,
    options: Markup,
    name: &str,
) -> Markup {
    html! {
        div class="flex flex-col gap-2" {
            label for=(id) class=(LABEL_CLASS) { (label) }
            div class="relative" {
                select id=(id) name=(name) class=(FORM_SELECT_CLASS)
                    aria-describedby=[hint.map(|(hint_id, _)| hint_id)] {
                    (options)
                }
                (select_chevron())
            }
            @if let Some((hint_id, text)) = hint {
                p id=(hint_id) class=(HINT_CLASS) { (text) }
            }
        }
    }
}

fn country_options(data: &SupportResourcesResponse) -> Markup {
    let selected = data.country.as_deref();
    let listed = |code: &str| data.listed_countries.iter().any(|listed| listed == code);
    html! {
        option value=(UNKNOWN_COUNTRY) selected[selected.is_none()] { "Other or unknown" }
        optgroup label="Countries with national helplines" {
            @for (code, name) in COUNTRY_NAMES.iter().filter(|(code, _)| listed(code)) {
                option value=(code) selected[selected == Some(*code)] { (name) }
            }
        }
        optgroup label="All countries" {
            @for (code, name) in COUNTRY_NAMES.iter().filter(|(code, _)| !listed(code)) {
                option value=(code) selected[selected == Some(*code)] { (name) }
            }
        }
    }
}

fn language_options(data: &SupportResourcesResponse) -> Markup {
    let selected = data.language.to_string();
    html! {
        @for (code, name) in LANGUAGE_NAMES {
            option value=(code) selected[selected == *code] { (name) }
        }
    }
}

fn checkbox_box() -> Markup {
    html! {
        span class="checkbox-custom mt-0.5 peer-focus-visible:ring-2 peer-focus-visible:ring-brand-primary peer-focus-visible:ring-offset-2" aria-hidden="true" {
            (PreEscaped(CHECKMARK_SVG))
        }
    }
}

fn helpline_details(helpline: &SupportResourcesResponseHelplinesItem) -> Vec<String> {
    let mut details = Vec::new();
    if let Some(phone) = &helpline.phone {
        details.push(format!("Call {phone}"));
    }
    if let Some(sms) = &helpline.sms {
        details.push(match &sms.keyword {
            Some(keyword) => format!("Text {keyword} to {}", sms.number),
            None => format!("Text {}", sms.number),
        });
    }
    match helpline.open {
        Some(SupportResourcesResponseHelplinesItemOpen::Always) => {
            details.push("24 hours".to_owned());
        }
        Some(SupportResourcesResponseHelplinesItemOpen::Scheduled) => {
            if let Some(hours) = &helpline.hours {
                details.push(hours.clone());
            }
        }
        None => {}
    }
    if helpline.audience == SupportResourcesResponseHelplinesItemAudience::YoungPeople {
        details.push("For young people".to_owned());
    }
    if helpline.fallback {
        details.push("General line".to_owned());
    }
    details
}

fn external_link(href: &str, label: &str, subject: &str) -> Markup {
    html! {
        a href=(href) target="_blank" rel="noreferrer noopener"
            class="text-sm text-blue-600 hover:text-blue-800 hover:underline" {
            (label)
            span class="sr-only" { ", " (subject) ", opens in a new tab" }
        }
    }
}

fn helpline_row(helpline: &SupportResourcesResponseHelplinesItem, checked: bool) -> Markup {
    let input_id = format!("support-helpline-{}", helpline.id);
    let details = helpline_details(helpline);
    let link_only = helpline.phone.is_none() && helpline.sms.is_none();
    html! {
        li class="flex flex-wrap items-start gap-x-3 gap-y-1 py-2" data-helpline=(helpline.id) {
            label for=(input_id) class="group flex min-w-0 flex-1 basis-56 cursor-pointer items-start gap-2" {
                input type="checkbox" id=(input_id) name="helpline" value=(helpline.id)
                    checked[checked] class="peer sr-only";
                (checkbox_box())
                span class="flex min-w-0 flex-col gap-0.5" {
                    span class="[overflow-wrap:anywhere] font-medium text-neutral-900 text-sm" { (helpline.name) }
                    @if !details.is_empty() {
                        span class="[overflow-wrap:anywhere] text-neutral-500 text-xs" {
                            (details.join(" \u{b7} "))
                        }
                    }
                }
            }
            @if let Some(chat_url) = &helpline.chat_url {
                (external_link(chat_url, "Web chat", &helpline.name))
            } @else if link_only {
                (external_link(&helpline.web_url, "Website", &helpline.name))
            }
        }
    }
}

fn options_card(view: &UserSupportView<'_>) -> Markup {
    let data = view.data;
    let user_id = view.origin.user_id;
    let selected = |id: &str| data.selected_helpline_ids.iter().any(|picked| picked == id);
    let topic = data.topic.to_string();
    let reason = data.reason.to_string();
    let helplines_error = view.errors.helplines.as_deref();
    html! {
        (section_card(Some("Options"), None, None, html! {
            form method="get" action={(view.base) "/users/" (user_id) "/support"}
                data-support-options="" class="flex flex-col gap-4" {
                (origin_fields(&view.origin))
                input type="hidden" name="pick" value="1";
                input type="hidden" name="helplines_for" value=(helplines_key(data.topic, data.country.as_deref()));
                (select_field("support-topic", "Topic", topic_hint(data.topic), html! {
                    @for (value, label) in TOPICS {
                        @let value = value.to_string();
                        option value=(value) selected[value == topic] { (label) }
                    }
                }, "topic"))
                @if has_message_origin(&view.origin)
                    && data.topic != SupportTopicSchema::ChildExploitation
                    && concern_allowed(&view.origin, data, view.can_close_reports) {
                    (select_field("support-reason", "Opening", None, html! {
                        @for (value, label) in REASONS {
                            @let value = value.to_string();
                            option value=(value) selected[value == reason] { (label) }
                        }
                    }, "reason"))
                }
                (select_field(
                    "support-country",
                    "Country",
                    Some(("support-country-hint", &country_hint(data))),
                    country_options(data),
                    "country",
                ))
                (select_field("support-language", "Message language", None, language_options(data), "language"))
                fieldset id="support-helplines" tabindex="-1" class="flex min-w-0 flex-col gap-2" aria-describedby=[helplines_error.map(|_| "support-helplines-error")] {
                    legend class={(LABEL_CLASS) " mb-2"} { "Helplines" }
                    ul class="flex flex-col divide-y divide-neutral-100" {
                        @for helpline in &data.helplines {
                            (helpline_row(helpline, selected(&helpline.id)))
                        }
                    }
                    p class="text-neutral-700 text-sm" data-emergency-line="" {
                        "Emergency: "
                        @match &data.emergency_number {
                            Some(number) => span class="font-medium" { (number) },
                            None => "their local emergency number",
                        }
                        span class="text-neutral-500" { ". Always in the message." }
                    }
                    @if let Some(error) = helplines_error {
                        p id="support-helplines-error" class=(FIELD_ERROR_CLASS) { (error) }
                    }
                }
                div class="flex flex-col gap-2" {
                    button type="submit" data-support-rebuild="" aria-describedby="support-rebuild-hint"
                        class={(BUTTON_BASE_CLASS) " " (SECONDARY_BUTTON_CLASS)} {
                        span { "Rebuild message" }
                    }
                    p id="support-rebuild-hint" class=(HINT_CLASS) {
                        "Builds the message again from these options. Your edits to it are replaced."
                    }
                }
            }
        }))
    }
}

fn error_summary(errors: &SendErrors, reports_shown: bool) -> Markup {
    if errors.is_empty() {
        return html! {};
    }
    let fields = [
        (errors.content.as_deref(), Some("#support-content")),
        (errors.helplines.as_deref(), Some("#support-helplines")),
        (
            errors.reports.as_deref(),
            reports_shown.then_some("#support-reports"),
        ),
    ];
    html! {
        div id="support-error-summary" role="alert" tabindex="-1" autofocus
            class="rounded-lg border border-red-200 bg-red-50 px-4 py-3 text-red-800 text-sm focus:outline-none focus-visible:ring-2 focus-visible:ring-red-400" {
            p class="font-medium" {
                (errors.summary.as_deref().unwrap_or("The message couldn't be sent. Nothing was changed."))
            }
            @let listed: Vec<_> = fields.iter().filter_map(|(error, href)| error.map(|error| (error, *href))).collect();
            @if !listed.is_empty() {
                ul class="mt-2 list-disc pl-5" {
                    @for (error, href) in listed {
                        li {
                            @match href {
                                Some(href) => a href=(href) class="underline" { (error) },
                                None => (error),
                            }
                        }
                    }
                }
            }
        }
    }
}

fn report_row(
    base: &str,
    report: &SupportResourcesResponseOpenReportsItem,
    checked: bool,
) -> Markup {
    let report_id = report.report_id.as_str();
    let input_id = format!("support-report-{report_id}");
    let label = report.reason_label.as_deref().unwrap_or("Report");
    html! {
        li class="flex flex-wrap items-start gap-x-3 gap-y-1 py-2" data-open-report=(report_id) {
            label for=(input_id) class="group flex min-w-0 flex-1 basis-56 cursor-pointer items-start gap-2" {
                input type="checkbox" id=(input_id) name="resolve_report" value=(report_id)
                    checked[checked] class="peer sr-only";
                (checkbox_box())
                span class="flex min-w-0 flex-col gap-0.5" {
                    span class="[overflow-wrap:anywhere] font-medium text-neutral-900 text-sm" { (label) }
                    span class="text-neutral-500 text-xs" {
                        "Reported " (format_admin_unix_timestamp(report.reported_at.timestamp()))
                        @if report.wellbeing {
                            " \u{b7} The reporter was worried about them"
                        }
                    }
                }
            }
            a href={(base) "/reports/" (report_id)} target="_blank" rel="noopener"
                class="text-sm text-blue-600 hover:text-blue-800 hover:underline" {
                "Open report" span class="sr-only" { " " (report_id) ", opens in a new tab" }
            }
        }
    }
}

fn reports_section(view: &UserSupportView<'_>) -> Markup {
    let Some(reports) = closable_reports(view.data, view.can_close_reports) else {
        return html! {};
    };
    let ticked = |report: &SupportResourcesResponseOpenReportsItem| match view.draft {
        Some(draft) => draft
            .resolve_report_ids
            .iter()
            .any(|id| id == report.report_id.as_str()),
        None => ticked_by_default(report),
    };
    let error = view.errors.reports.as_deref();
    html! {
        fieldset id="support-reports" tabindex="-1" class="flex min-w-0 flex-col gap-2"
            aria-describedby=[error.map(|_| "support-reports-error")] {
            legend class={(LABEL_CLASS) " mb-2"} { "Close these reports as support offered" }
            @if reports.is_empty() {
                p class="text-neutral-500 text-sm" { "No open reports on this user." }
            } @else {
                ul class="flex flex-col divide-y divide-neutral-100" {
                    @for report in reports {
                        (report_row(view.base, report, ticked(report)))
                    }
                }
            }
            @if let Some(error) = error {
                p id="support-reports-error" class=(FIELD_ERROR_CLASS) { (error) }
            }
        }
    }
}

fn recent_send_notice(view: &UserSupportView<'_>) -> Markup {
    let Some(last_sent_at) = view.data.last_sent_at else {
        return html! {};
    };
    let age = format_age(view.now - last_sent_at.timestamp());
    html! {
        p class="rounded-lg bg-amber-50 px-4 py-3 text-amber-800 text-sm" data-recent-send="" {
            "A support message went to this user " (age) "."
        }
    }
}

fn blocked_card(notice: &str) -> Markup {
    section_card(
        None,
        None,
        None,
        html! {
            p class="text-neutral-700 text-sm" role="status" data-support-blocked="" {
                (notice)
            }
        },
    )
}

fn send_card(view: &UserSupportView<'_>) -> Markup {
    let data = view.data;
    let content = view
        .draft
        .map_or(data.content.as_str(), |draft| draft.content.as_str());
    let no_helplines =
        data.blocked_reason == Some(SupportResourcesBlockedReasonSchema::NoHelplines);
    let edited = view
        .draft
        .is_some_and(|draft| draft.content != data.content);
    let content_error = view.errors.content.as_deref();
    let described_by = if content_error.is_some() {
        "support-content-count support-content-error"
    } else {
        "support-content-count"
    };
    let send_described_by = if no_helplines {
        "support-send-hint support-options-stale support-send-unknown"
    } else {
        "support-options-stale support-send-unknown"
    };
    html! {
        (section_card(None, None, None, html! {
            form method="post" action=(support_href(view.base, &view.origin))
                data-support-send="" data-admin-result-form="true" data-admin-toast="false" class="flex flex-col gap-4" {
                (crate::templates::components::form::csrf_input(view.csrf_token))
                input type="hidden" name="topic" value=(data.topic.to_string());
                input type="hidden" name="reason" value=(data.reason.to_string());
                input type="hidden" name="country" value=(country_value(data.country.as_deref()));
                input type="hidden" name="language" value=(data.language.to_string());
                @for id in &data.selected_helpline_ids {
                    input type="hidden" name="helpline" value=(id);
                }
                (error_summary(view.errors, closable_reports(data, view.can_close_reports).is_some()))
                div class="flex flex-col gap-2" {
                    label for="support-content" class=(LABEL_CLASS) { "Message" }
                    textarea id="support-content" name="content" rows="14" maxlength=(CONTENT_LIMIT)
                        required aria-describedby=(described_by) aria-invalid=[content_error.map(|_| "true")]
                        data-edited=[edited.then_some("")]
                        class={(FORM_TEXTAREA_CLASS) " min-h-[18rem] leading-relaxed"} {
                        (content)
                    }
                    p id="support-content-count" class=(HINT_CLASS) { (content_count(content)) }
                    @if let Some(error) = content_error {
                        p id="support-content-error" class=(FIELD_ERROR_CLASS) { (error) }
                    }
                }
                @if let Some(english) = &data.content_en {
                    details class="rounded-lg bg-neutral-50 px-4 py-3" {
                        summary class="cursor-pointer font-medium text-neutral-700 text-sm" { "English version" }
                        p class="mt-3 whitespace-pre-wrap [overflow-wrap:anywhere] text-neutral-700 text-sm leading-relaxed" data-content-en="" {
                            (english)
                        }
                    }
                }
                (reports_section(view))
                (recent_send_notice(view))
                div class="flex flex-col" {
                    button type="submit" data-support-submit="" disabled[no_helplines]
                        aria-describedby=(send_described_by)
                        class={(BUTTON_BASE_CLASS) " " (PRIMARY_BUTTON_CLASS) " max-sm:w-full disabled:cursor-not-allowed disabled:opacity-50 aria-disabled:cursor-not-allowed aria-disabled:opacity-50"} {
                        span { "Send message" }
                    }
                    p id="support-options-stale" class={(HINT_CLASS) " not-empty:mt-2"} aria-live="polite"
                        data-message="The options changed. Rebuild the message before sending." {}
                    p id="support-send-unknown" class={(FIELD_ERROR_CLASS) " not-empty:mt-2"} aria-live="polite"
                        data-message=(SEND_UNKNOWN_RELOAD) {}
                    @if no_helplines {
                        p id="support-send-hint" class={(HINT_CLASS) " mt-2"} { "Choose at least one helpline." }
                    }
                }
            }
        }))
    }
}

pub fn closed_reports_summary(resolved: usize, failed: usize) -> String {
    let mut message = "Support message sent.".to_owned();
    if resolved > 0 {
        message.push_str(&format!(
            " Closed {} as support offered.",
            count_noun(resolved as u64, "report", "reports")
        ));
    }
    if failed > 0 {
        message.push_str(&format!(
            " {} couldn't be closed. Close {} from the report page.",
            count_noun(failed as u64, "report", "reports"),
            if failed == 1 { "it" } else { "them" }
        ));
    }
    message
}

pub fn user_support_title(data: &SupportResourcesResponse) -> String {
    format!("Offer support to {}", data.user.username)
}

pub fn user_support_body(view: &UserSupportView<'_>) -> Markup {
    let (back_href, back_label) = back_link(view.base, &view.origin);
    html! {
        div class="flex flex-col gap-6" data-user-support=(view.origin.user_id) {
            (page_header_with_back(
                &user_support_title(view.data),
                Some(topic_label(view.data.topic)),
                &back_href,
                Some(back_label),
            ))
            @if let Some(notice) = view.data.blocked_reason.and_then(blocked_notice) {
                (blocked_card(notice))
            } @else {
                div class="grid grid-cols-1 gap-6 lg:grid-cols-5" {
                    div class="min-w-0 lg:col-span-2" { (options_card(view)) }
                    div class="min-w-0 lg:col-span-3" { (send_card(view)) }
                }
            }
        }
    }
}
