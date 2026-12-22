// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeMap;

use maud::{Markup, PreEscaped, html};

use super::badge::{BadgeVariant, badge};
use super::enforcement_fields::{TakeAction, take_action_href};
use super::icons::paperclip_icon;
use super::media::user_avatar_url;
use super::nsfw_indicators::{attachment_nsfw_badge, channel_nsfw_state_badge};
use super::user_display::format_user_display;
use crate::config::AdminConfig;
use crate::utils::timestamps::format_admin_timestamp;
use fluxer_markdown_parser::{EmojiContext, ParserFlags, SpanUnits, analyze_markdown};

use super::message_data::{Attachment, Embed, Message, Poll};
use super::message_system::{is_system_message, system_message};
use crate::utils::file_size::format_file_size;

fn is_image(att: &Attachment) -> bool {
    att.content_type
        .as_deref()
        .is_some_and(|ct| ct.starts_with("image/"))
}

fn attachment_meta(att: &Attachment) -> Option<String> {
    let parts: Vec<String> = [att.content_type.clone(), att.size.map(format_file_size)]
        .into_iter()
        .flatten()
        .collect();
    (!parts.is_empty()).then(|| format!("({})", parts.join(", ")))
}

fn render_image_attachments(msg: &Message, include_delete: bool) -> Markup {
    let mut images = msg.attachments.iter().filter(|a| is_image(a)).peekable();
    if images.peek().is_none() {
        return html! {};
    }
    let spacer = if !msg.content.is_empty() {
        "mt-2 space-y-3"
    } else {
        "mt-1 space-y-3"
    };
    html! {
        div class=(spacer) {
            @for att in images {
                div class="max-w-xl overflow-hidden rounded-xl border border-neutral-200 bg-neutral-50" {
                    a href=(att.url) target="_blank" rel="noopener noreferrer"
                      class="block overflow-hidden bg-neutral-100" {
                        img src=(att.url) alt=(att.filename) loading="lazy"
                            class="block max-h-96 w-full scale-110 object-contain blur-2xl \
                                   transition-[filter,transform] duration-150 \
                                   hover:scale-100 hover:blur-none";
                    }
                    div class="space-y-2 p-3" {
                        div class="flex flex-wrap items-center gap-2 text-xs" {
                            a href=(att.url) target="_blank" rel="noopener noreferrer"
                              class="font-medium text-blue-600 hover:underline" { (att.filename) }
                            @if let Some(meta) = attachment_meta(att) {
                                span class="text-neutral-500" { (meta) }
                            }
                            (attachment_nsfw_badge(att.nsfw.unwrap_or(false)))
                        }
                        @if include_delete {
                            div class="flex flex-wrap gap-2" {
                                button type="button"
                                    class="delete-message-btn rounded bg-white px-2.5 py-1 \
                                           text-red-600 text-xs shadow-sm ring-1 ring-neutral-200 \
                                           transition-colors hover:bg-red-50 hover:text-red-700"
                                    data-channel-id=(msg.channel_id)
                                    data-message-id=(msg.id) { "Delete" }
                            }
                        }
                    }
                }
            }
        }
    }
}

fn render_other_attachments(msg: &Message, has_content_or_images: bool) -> Markup {
    let mut others = msg.attachments.iter().filter(|a| !is_image(a)).peekable();
    if others.peek().is_none() {
        return html! {};
    }
    let spacer = if has_content_or_images {
        "mt-1.5 space-y-1"
    } else {
        "space-y-1"
    };
    html! {
        div class=(spacer) {
            @for att in others {
                div class="flex flex-wrap items-center gap-2 text-xs" data-message-attachment=(att.id) {
                    (paperclip_icon("text-neutral-400"))
                    span class="text-neutral-600" { "Attachment:" }
                    a href=(att.url) target="_blank" rel="noopener noreferrer"
                      class="text-blue-600 hover:underline" { (att.filename) }
                    @if let Some(meta) = attachment_meta(att) {
                        span class="text-neutral-500" { (meta) }
                    }
                    (attachment_nsfw_badge(att.nsfw.unwrap_or(false)))
                }
            }
        }
    }
}

fn safe_link(url: &str) -> Option<&str> {
    (url.starts_with("https://") || url.starts_with("http://")).then_some(url)
}

enum ContentPart<'a> {
    Text(&'a str),
    MaskedLink {
        label: String,
        url: String,
        in_spoiler: bool,
    },
}

fn content_parts(content: &str) -> Vec<ContentPart<'_>> {
    let refs = analyze_markdown(
        content,
        ParserFlags::ALL,
        EmojiContext::default(),
        Some(SpanUnits::Utf8),
    );
    let mut parts = Vec::new();
    let mut cursor = 0usize;
    for link in refs.links {
        let Some(label) = link.text_plain.filter(|_| link.source.starts_with('[')) else {
            continue;
        };
        if safe_link(&link.url).is_none() {
            continue;
        }
        let Some([start, end]) = link.span else {
            continue;
        };
        if !content.is_char_boundary(start) || !content.is_char_boundary(end) {
            continue;
        }
        if start < cursor {
            continue;
        }
        if start > cursor {
            parts.push(ContentPart::Text(&content[cursor..start]));
        }
        parts.push(ContentPart::MaskedLink {
            label,
            url: link.url,
            in_spoiler: link.in_spoiler,
        });
        cursor = end;
    }
    if cursor < content.len() {
        parts.push(ContentPart::Text(&content[cursor..]));
    }
    parts
}

fn render_content(content: &str) -> Markup {
    html! {
        @for part in content_parts(content) {
            @match part {
                ContentPart::Text(text) => (text),
                ContentPart::MaskedLink { label, url, in_spoiler } => {
                    @if in_spoiler {
                        span class="text-neutral-500 text-xs" data-masked-link-spoiler="" { "spoiler " }
                    }
                    a href=(url) target="_blank" rel="noopener noreferrer" title=(url)
                        class="text-blue-600 hover:underline" data-masked-link="" { (label) }
                    " "
                    span class="text-neutral-500 text-xs break-all" data-masked-link-url="" { "(" (url) ")" }
                },
            }
        }
    }
}

fn render_embed_image(url: &str, alt: &str, class: &str) -> Markup {
    match safe_link(url) {
        Some(href) => html! {
            a href=(href) target="_blank" rel="noopener noreferrer"
              class="block overflow-hidden rounded bg-neutral-100" {
                img src=(href) alt=(alt) loading="lazy"
                    class={(class) " scale-110 object-contain blur-2xl \
                                    transition-[filter,transform] duration-150 \
                                    hover:scale-100 hover:blur-none"};
            }
        },
        None => html! {},
    }
}

fn embed_has_text(embed: &Embed) -> bool {
    embed.title.is_some()
        || embed.description.is_some()
        || embed.author_name.is_some()
        || !embed.fields.is_empty()
        || embed.footer_text.is_some()
}

fn embed_label(embed: &Embed) -> String {
    let kind = match embed.kind.as_deref() {
        Some("image") => "image",
        Some("gifv") => "GIF",
        Some("video") => "video",
        Some("audio") => "audio",
        _ => "link",
    };
    match (embed.provider_name.as_deref(), embed.url.as_deref()) {
        (_, Some(url)) => format!("{kind} from {url}"),
        (Some(provider), None) => format!("{kind} from {provider}"),
        (None, None) => kind.to_owned(),
    }
}

fn render_embed(embed: &Embed) -> Markup {
    html! {
        div class="max-w-xl rounded-lg border border-neutral-200 border-l-4 border-l-neutral-400 \
                   bg-neutral-50 p-3 text-sm"
            data-message-embed="" {
            div class="flex gap-3" {
                div class="min-w-0 flex-1 space-y-1" {
                    @if !embed_has_text(embed) {
                        div class="break-words text-neutral-600 text-xs" data-message-embed-label="" {
                            "Embed: " (embed_label(embed))
                        }
                    }
                    @if let Some(author) = &embed.author_name {
                        div class="font-medium text-neutral-700 text-xs" { (author) }
                    }
                    @if let Some(title) = &embed.title {
                        @match embed.url.as_deref().and_then(safe_link) {
                            Some(href) => a href=(href) target="_blank" rel="noopener noreferrer"
                                class="block break-words font-semibold text-blue-600 hover:underline" {
                                (title)
                            },
                            None => div class="break-words font-semibold text-neutral-900" { (title) },
                        }
                    }
                    @if let Some(description) = &embed.description {
                        div class="whitespace-pre-wrap break-words text-neutral-800 leading-snug" {
                            (description)
                        }
                    }
                    @if !embed.fields.is_empty() {
                        div class="grid gap-2 pt-1" style="grid-template-columns:repeat(3,minmax(0,1fr));" {
                            @for field in &embed.fields {
                                @let span = if field.inline { "" } else { "grid-column:1/-1;" };
                                div class="min-w-0" style=(span) {
                                    div class="break-words font-semibold text-neutral-900 text-xs" {
                                        (field.name)
                                    }
                                    div class="whitespace-pre-wrap break-words text-neutral-700 text-xs" {
                                        (field.value)
                                    }
                                }
                            }
                        }
                    }
                }
                @if let Some(thumbnail) = &embed.thumbnail_url {
                    div class="flex-shrink-0" style="width:80px;" {
                        (render_embed_image(thumbnail, "Embed thumbnail", "block max-h-20 w-full"))
                    }
                }
            }
            @if let Some(image) = &embed.image_url {
                div class="mt-2" {
                    (render_embed_image(image, "Embed image", "block max-h-96 w-full"))
                }
            }
            @if embed.footer_text.is_some() || embed.nsfw {
                div class="mt-2 flex flex-wrap items-center gap-2 text-neutral-500 text-xs" {
                    @if let Some(footer) = &embed.footer_text {
                        span class="break-words" { (footer) }
                    }
                    (attachment_nsfw_badge(embed.nsfw))
                }
            }
        }
    }
}

fn render_embeds(msg: &Message) -> Markup {
    if msg.embeds.is_empty() {
        return html! {};
    }
    let spacer = if !msg.content.is_empty() || !msg.attachments.is_empty() {
        "mt-2 space-y-2"
    } else {
        "mt-1 space-y-2"
    };
    html! {
        div class=(spacer) {
            @for embed in &msg.embeds {
                (render_embed(embed))
            }
        }
    }
}

fn render_stickers(msg: &Message) -> Markup {
    html! {
        @for sticker in &msg.stickers {
            div class="mt-1 text-neutral-600 text-xs" data-message-sticker=(sticker.id) {
                "Sticker: " (sticker.name)
            }
        }
    }
}

fn render_system_message(msg: &Message) -> Markup {
    let system = system_message(msg);
    html! {
        div class="text-neutral-700 text-sm leading-snug" data-message-system=(msg.message_type) {
            span class="italic" { (system.text) }
        }
        @for detail in &system.details {
            div class="text-neutral-500 text-xs" { (detail) }
        }
    }
}

fn render_body(msg: &Message, include_delete: bool, content_class: &str) -> Markup {
    let has_images = msg.attachments.iter().any(is_image);
    let has_content_or_images = !msg.content.is_empty() || has_images;
    if is_system_message(msg) {
        return render_system_message(msg);
    }
    html! {
        @if !msg.content.is_empty() {
            div class=(content_class) { (render_content(&msg.content)) }
        }
        @if let Some(poll) = &msg.poll {
            (render_poll(poll))
        }
        @if !msg.attachments.is_empty() {
            (render_image_attachments(msg, include_delete))
            (render_other_attachments(msg, has_content_or_images))
        }
        (render_stickers(msg))
        (render_embeds(msg))
        (render_missing_attachments(msg))
        @if msg.content.is_empty() && msg.poll.is_none() && msg.attachments.is_empty()
            && msg.stickers.is_empty() && msg.embeds.is_empty() && msg.missing_attachments.is_empty() {
            div class="text-neutral-500 text-xs italic" data-message-empty="" { "No text, attachments or embeds." }
        }
    }
}

fn render_missing_attachments(msg: &Message) -> Markup {
    if msg.missing_attachments.is_empty() {
        return html! {};
    }
    html! {
        div class="mt-1.5 space-y-1" {
            @for att in &msg.missing_attachments {
                div class="flex flex-wrap items-center gap-2 text-amber-800 text-xs"
                    data-missing-attachment=(att.id) {
                    (paperclip_icon("text-amber-500"))
                    span class="break-words" {
                        @if att.filename.is_empty() {
                            "An attachment was not preserved in the report snapshot"
                        } @else {
                            (att.filename) " was not preserved in the report snapshot"
                        }
                    }
                }
            }
        }
    }
}

fn render_poll(poll: &Poll) -> Markup {
    let mut answers = BTreeMap::new();
    for answer in poll.answers.iter().flatten() {
        let text = answer
            .poll_media
            .as_ref()
            .and_then(|media| media.text.as_deref())
            .unwrap_or("");
        answers.insert(answer.answer_id.unwrap_or_default(), (text, 0_i32));
    }
    let results = poll.results.as_ref();
    let counts_hidden = results.is_some_and(|results| results.answer_counts.is_none());
    let total_votes = results
        .and_then(|results| results.total_votes)
        .unwrap_or_default();
    let results_label = match poll.results_visibility.unwrap_or_default() {
        1 => "Results show after voting",
        2 => "Results show when the poll ends",
        _ => "Results always show",
    };
    for answer_count in results
        .and_then(|results| results.answer_counts.as_ref())
        .into_iter()
        .flatten()
    {
        if let Some((_, count)) = answers.get_mut(&answer_count.id.unwrap_or_default()) {
            *count = answer_count.count.unwrap_or_default();
        }
    }
    let question = poll
        .question
        .as_ref()
        .and_then(|question| question.text.as_deref())
        .unwrap_or_default();
    let finalized = results
        .and_then(|results| results.is_finalized)
        .unwrap_or(false);
    html! {
        div class="flex flex-col items-stretch gap-2 max-w-xl rounded-xl border border-neutral-200 bg-neutral-50 p-4" {
            p class="text-sm font-medium text-neutral-900" { (question) }
            @for (text, count) in answers.values() {
                div class="flex flex-row items-center gap-2 rounded-lg border border-neutral-300 bg-neutral-100 p-2" {
                    p class="text-sm w-full" { (text) }
                    @if !counts_hidden {
                        p class="text-xs whitespace-nowrap" {
                            (count) @if *count == 1 { " vote" } @else { " votes" }
                        }
                    }
                }
            }
            p class="text-xs text-neutral-600" {
                @if finalized { "Ended " } @else { "Ends " }
                (poll.expiry.as_deref().unwrap_or(""))
                " \u{00b7} "
                @if poll.allow_multiselect.unwrap_or_default() { "Multiple answers" } @else { "One answer" }
                @if poll.anonymous_voting.unwrap_or_default() { " \u{00b7} Anonymous" }
            }
            @if poll.anonymous_voting.unwrap_or_default() && poll.moderators_see_votes.unwrap_or_default() {
                p class="text-xs text-neutral-600" { "Moderators can see votes" }
            }
            p class="text-xs text-neutral-600" {
                (results_label)
                @if counts_hidden {
                    ", " (total_votes) @if total_votes == 1 { " vote so far" } @else { " votes so far" }
                }
            }
        }
    }
}

fn copy_button(value: &str, label: &str) -> Markup {
    html! {
        button type="button"
            class="cursor-pointer text-blue-600 hover:underline"
            data-copy-value=(value)
            onclick="window.__adminCopyToClipboard && window.__adminCopyToClipboard(this.dataset.copyValue, this, 'Copied')" {
            (label)
        }
    }
}

fn message_meta(msg: &Message, jump_link: Option<&str>, take_action: Option<&str>) -> Markup {
    html! {
        div class="mt-1 flex flex-wrap items-center gap-x-2 gap-y-0.5 text-neutral-400 text-xs" {
            span class="select-all" { (msg.id) }
            @if let Some(href) = take_action {
                a href=(href) class="text-blue-600 hover:underline" { "Take action" }
            }
            @if let Some(link) = jump_link {
                (copy_button(link, "Copy link"))
            }
            (copy_button(&msg.id, "Copy message ID"))
            @if !msg.channel_id.is_empty() {
                (copy_button(&msg.channel_id, "Copy channel ID"))
            }
        }
    }
}

fn message_jump_link(web_app_endpoint: &str, msg: &Message) -> Option<String> {
    if msg.channel_id.is_empty() {
        return None;
    }
    Some(format!(
        "{}/channels/{}/{}/{}",
        web_app_endpoint.trim_end_matches('/'),
        msg.guild_id.as_deref().unwrap_or("@me"),
        msg.channel_id,
        msg.id
    ))
}

fn message_row(
    base_path: &str,
    avatar_url: &str,
    msg: &Message,
    include_delete: bool,
    is_highlighted: bool,
    is_grouped: bool,
    meta: &Markup,
) -> Markup {
    let hover = if is_highlighted {
        " hover:bg-amber-100"
    } else {
        " hover:bg-neutral-800/[.04]"
    };
    let highlight = if is_highlighted {
        " rounded-lg bg-amber-100/90 ring-1 ring-inset ring-amber-300/90 shadow-sm"
    } else {
        ""
    };
    let has_images = msg.attachments.iter().any(is_image);

    if is_grouped {
        let row_class =
            format!("group relative py-0.5 pr-4 pl-4 transition-colors{hover}{highlight}");
        return html! {
            div class=(row_class)
                style="display:grid;grid-template-columns:16px 40px 16px minmax(0,1fr);\
                       min-height:1.375rem;"
                data-message-id=(msg.id) data-message-row="" {
                div style="grid-column:1/span 3;" {}
                div class="min-w-0" style="grid-column:4;" {
                    (render_body(msg, include_delete, "whitespace-pre-wrap break-words text-neutral-800 text-sm leading-snug"))
                    (meta)
                    @if include_delete && !has_images {
                        div class="absolute top-0 right-2 hidden group-hover:block" {
                            button type="button"
                                class="delete-message-btn rounded bg-white px-2 py-0.5 \
                                       text-red-600 text-xs shadow-sm ring-1 ring-neutral-200 \
                                       transition-colors hover:bg-red-50 hover:text-red-700"
                                data-channel-id=(msg.channel_id)
                                data-message-id=(msg.id) { "Delete" }
                        }
                    }
                }
            }
        };
    }

    let tag = format_user_display(
        msg.author_global_name.as_deref(),
        Some(&msg.author_username),
        None,
        false,
    );
    let row_class = format!(
        "group relative mt-4 py-0.5 pr-4 pl-4 transition-colors first:mt-0{hover}{highlight}"
    );
    html! {
        div class=(row_class)
            style="display:grid;grid-template-columns:16px 40px 16px minmax(0,1fr);"
            data-message-id=(msg.id) data-message-row="" {
            div style="grid-row:1;grid-column:1;" {}
            @if let Some(webhook_id) = &msg.webhook_id {
                span title=(webhook_id) class="block flex-shrink-0"
                  style="grid-row:1;grid-column:2;align-self:start;" {
                    img src=(avatar_url) alt=(msg.author_username)
                        class="rounded-full" style="width:40px;height:40px;";
                }
            } @else {
                a href={(base_path) "/users/" (msg.author_id)}
                  title=(msg.author_id) class="block flex-shrink-0"
                  style="grid-row:1;grid-column:2;align-self:start;" {
                    img src=(avatar_url) alt=(msg.author_username)
                        class="rounded-full" style="width:40px;height:40px;";
                }
            }
            div style="grid-row:1;grid-column:3;" {}
            div class="min-w-0" style="grid-column:4;" {
                div class="flex items-baseline gap-2" {
                    @if let Some(webhook_id) = &msg.webhook_id {
                        span class="font-medium text-neutral-900 text-sm"
                          title=(webhook_id) data-message-webhook=(webhook_id) { (msg.author_username) }
                        span class="self-center" { (badge("Webhook", BadgeVariant::Info)) }
                    } @else {
                        a href={(base_path) "/users/" (msg.author_id)}
                          class="font-medium text-neutral-900 text-sm hover:underline"
                          title=(msg.author_id) { (tag) }
                        @if msg.author_bot == Some(true) {
                            span class="self-center" data-message-author-bot=(msg.author_id) {
                                (badge("Bot", BadgeVariant::Info))
                            }
                        }
                    }
                    span class="text-neutral-400 text-xs" {
                        " \u{2014} " (format_admin_timestamp(&msg.timestamp))
                    }
                    (channel_nsfw_state_badge(
                        msg.channel_nsfw.unwrap_or(false),
                        None, None, msg.guild_nsfw,
                        msg.channel_content_warning_level,
                        msg.channel_content_warning_text.as_deref(),
                        true,
                    ))
                }
                div class="mt-0.5" {
                    (render_body(msg, include_delete, "whitespace-pre-wrap break-words text-neutral-800 text-sm leading-snug"))
                }
                (meta)
            }
            @if include_delete && !has_images {
                div class="absolute top-1 right-2 hidden group-hover:block" {
                    button type="button"
                        class="delete-message-btn rounded bg-white px-2 py-0.5 \
                               text-red-600 text-xs shadow-sm ring-1 ring-neutral-200 \
                               transition-colors hover:bg-red-50 hover:text-red-700"
                        data-channel-id=(msg.channel_id)
                        data-message-id=(msg.id) { "Delete" }
                }
            }
        }
    }
}

pub fn message_list(
    config: &AdminConfig,
    base_path: &str,
    messages: &[Message],
    include_delete: bool,
    highlight_message_id: Option<&str>,
    take_action: Option<&TakeAction<'_>>,
) -> Markup {
    html! {
        div class="divide-y-0" {
            @for (i, msg) in messages.iter().enumerate() {
                @let is_grouped = i > 0
                    && !is_system_message(msg)
                    && !is_system_message(&messages[i - 1])
                    && messages[i - 1].author_id == msg.author_id
                    && messages[i - 1].author_username == msg.author_username;
                @let is_highlighted = highlight_message_id == Some(msg.id.as_str());
                @let avatar_url = user_avatar_url(
                    config, &msg.author_id, msg.author_avatar.as_deref(), 160, true,
                );
                @let take_action_href = take_action
                    .filter(|action| {
                        msg.webhook_id.is_none()
                            && action.author_id.is_none_or(|author_id| author_id == msg.author_id)
                    })
                    .map(|action| take_action_href(
                        base_path,
                        &msg.author_id,
                        action.report_id,
                        Some((&msg.channel_id, &msg.id)),
                    ));
                @let jump_link = message_jump_link(&config.web_app_endpoint, msg);
                @let meta = message_meta(msg, jump_link.as_deref(), take_action_href.as_deref());
                (message_row(
                    base_path, &avatar_url, msg,
                    include_delete, is_highlighted, is_grouped,
                    &meta,
                ))
            }
        }
    }
}

pub fn message_delete_prefill_script() -> Markup {
    html! {
        script defer { (PreEscaped(MESSAGE_DELETE_PREFILL_SCRIPT)) }
    }
}

const MESSAGE_DELETE_PREFILL_SCRIPT: &str = r#"(function() {
    if (window.__fluxerMessageDeletePrefill) return;
    window.__fluxerMessageDeletePrefill = true;
    document.addEventListener('click', function(e) {
        var t = e.target;
        if (!(t instanceof HTMLElement)) return;
        var button = t.closest('.delete-message-btn');
        var form = document.getElementById('delete-message-form');
        if (!(button instanceof HTMLButtonElement) || !form) return;
        e.preventDefault();
        form.querySelector('[name="channel_id"]').value = button.dataset.channelId || '';
        form.querySelector('[name="message_id"]').value = button.dataset.messageId || '';
        form.scrollIntoView({behavior: 'smooth', block: 'center'});
        form.querySelector('[name="basis"]').focus({preventScroll: true});
    });
})();"#;
