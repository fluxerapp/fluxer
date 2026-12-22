// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::{
    api::types::{BlocklistEntry, BlocklistEntryPage},
    config::AdminConfig,
    middleware::auth::AuthContext,
    templates::{
        components::{
            form::csrf_input,
            page_container::page_header,
            table::{data_table, empty_state, table_cell, table_row},
        },
        layout::admin_layout,
        pages::blocklist_helpers::{
            BlocklistActionVariant, blocklist_action_card, blocklist_text_field,
        },
    },
    utils::timestamps::format_admin_timestamp,
};
use maud::{Markup, html};

pub const ROUTE: &str = "/ip-block-exemptions";
pub const ACTIVE_PAGE: &str = "ip-block-exemptions";
const TITLE: &str = "IP Block Exemptions";
const PAGE_DESCRIPTION: &str = "An account with one of these verified email addresses can sign up, sign in and \
     connect from networks on an automated network list. Staff blocks of an address or range and enforcement \
     decisions still apply. An enforcement decision against the account removes its entry.";

pub const EXEMPTION_DURATIONS: &[(u32, &str)] = &[
    (720, "30 days"),
    (2160, "90 days"),
    (8760, "365 days"),
    (0, "No expiry"),
];

pub fn duration_select(id: &str) -> Markup {
    html! {
        div class="space-y-1" {
            label for=(id) class="block text-sm font-medium text-neutral-700" { "Expires after" }
            select id=(id) name="duration_hours"
                class="block w-full rounded-md border border-neutral-300 px-3 py-2 text-sm \
                       shadow-sm focus:border-brand-primary focus:outline-none focus:ring-1 \
                       focus:ring-brand-primary" {
                @for &(value, label) in EXEMPTION_DURATIONS {
                    option value=(value) { (label) }
                }
            }
        }
    }
}

pub fn ip_block_exemptions_page(
    config: &AdminConfig,
    auth: &AuthContext,
    flash: Option<&crate::api::types::FlashMessage>,
    csrf_token: &str,
    entries: Option<&BlocklistEntryPage>,
) -> Markup {
    let base = &config.base_path;
    let content = html! {
        (page_header(TITLE, Some(PAGE_DESCRIPTION)))
        div class="grid gap-6 lg:grid-cols-2" {
            (add_card(base, csrf_token))
            (check_card(base, csrf_token))
        }
        div class="mt-6" {
            (entries_card(base, csrf_token, entries))
        }
    };
    admin_layout(config, auth, TITLE, ACTIVE_PAGE, flash, content)
}

fn add_card(base: &str, csrf_token: &str) -> Markup {
    let action_url = format!("{base}{ROUTE}?action=add&_csrf={csrf_token}");
    blocklist_action_card(
        "Add an email address",
        &action_url,
        csrf_token,
        html! {
            (blocklist_text_field("email", "Email address", "user@example.com", true))
            (duration_select("duration_hours"))
            (blocklist_text_field("audit_log_reason", "Private reason (audit log, optional)", "Support conversation or reason", false))
        },
        "Add",
        BlocklistActionVariant::Primary,
    )
}

fn check_card(base: &str, csrf_token: &str) -> Markup {
    let action_url = format!("{base}{ROUTE}?action=check&_csrf={csrf_token}");
    blocklist_action_card(
        "Check an email address",
        &action_url,
        csrf_token,
        html! {
            (blocklist_text_field("email", "Email address", "user@example.com", true))
        },
        "Check",
        BlocklistActionVariant::Primary,
    )
}

fn entries_card(base: &str, csrf_token: &str, entries: Option<&BlocklistEntryPage>) -> Markup {
    html! {
        div class="rounded-lg border border-neutral-200 bg-white p-4 shadow-sm sm:p-6" {
            div class="mb-4 flex items-center justify-between gap-4" {
                h3 class="text-base font-medium text-neutral-900" { "Exempt email addresses" }
                a href={(base) (ROUTE)} class="text-sm text-brand-primary hover:underline" { "Refresh" }
            }
            @match entries {
                None => {
                    p class="text-sm text-red-700" { "Failed to load the exempt email addresses" }
                }
                Some(page) => {
                    (entries_table(base, csrf_token, page))
                }
            }
        }
    }
}

fn entries_table(base: &str, csrf_token: &str, page: &BlocklistEntryPage) -> Markup {
    if page.items.is_empty() {
        return empty_state("No email addresses are exempt");
    }
    let next_after = page.next_after.as_deref().filter(|_| page.has_more);
    html! {
        (data_table(
            &["Email address", "Added", "Expires", ""],
            html! {
                @for entry in &page.items {
                    (entry_row(base, csrf_token, entry))
                }
            },
        ))
        @if let Some(next) = next_after {
            div class="mt-4" {
                a href={(base) (ROUTE) "?after=" (urlencoding::encode(next))}
                    class="text-sm text-brand-primary hover:underline" {
                    "Next page"
                }
            }
        }
    }
}

fn entry_row(base: &str, csrf_token: &str, entry: &BlocklistEntry) -> Markup {
    let action_url = format!("{base}{ROUTE}?action=remove&_csrf={csrf_token}");
    table_row(html! {
        (table_cell(false, html! { code class="break-all" { (entry.value) } }))
        (table_cell(true, html! { (entry.created_at.as_deref().map(format_admin_timestamp).unwrap_or_default()) }))
        (table_cell(true, html! { (entry.expires_at.as_deref().map_or_else(|| "Never".to_owned(), format_admin_timestamp)) }))
        (table_cell(false, html! {
            form method="post" action=(action_url) {
                (csrf_input(csrf_token))
                input type="hidden" name="email" value=(entry.value);
                button type="submit" class="text-sm font-medium text-red-600 hover:text-red-700" {
                    "Remove"
                }
            }
        }))
    })
}
