// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::{
    api::generated::types::{
        AdminUserCustomStatusResponse, CustomStatusResponse, EnforcementKindType,
    },
    templates::components::{
        data_field::data_field_text,
        enforcement_fields::{BasisFields, DecisionFields, FIELD_HELP_CLASS, basis_fields},
        form::{csrf_input, form_actions, submit_button},
    },
    utils::timestamps::format_admin_unix_timestamp,
};
use maud::{Markup, html};

pub const CUSTOM_STATUS_ID: &str = "custom-status";

pub struct CustomStatusForm<'a> {
    pub action_url: &'a str,
    pub csrf_token: &'a str,
    pub report_ids: &'a [String],
    pub user_flags: Option<u64>,
    pub can_clear: bool,
}

fn status_value(status: &CustomStatusResponse) -> String {
    let emoji = match (&status.emoji_id, &status.emoji_name) {
        (Some(id), name) => Some(format!(
            ":{}: ({})",
            name.as_deref().unwrap_or_default(),
            id.as_str()
        )),
        (None, name) => name.clone(),
    };
    [emoji, status.text.clone()]
        .into_iter()
        .flatten()
        .filter(|part| !part.is_empty())
        .collect::<Vec<_>>()
        .join(" ")
}

pub fn custom_status_body(
    live: Option<&AdminUserCustomStatusResponse>,
    form: &CustomStatusForm<'_>,
) -> Markup {
    let Some(live) = live else {
        return html! {
            p class="text-sm text-neutral-600" { "The current custom status could not be loaded." }
        };
    };
    let Some(status) = live.custom_status.as_ref() else {
        return html! {
            p class="text-sm text-neutral-600" { "No custom status is set right now." }
        };
    };
    let expires_at = status
        .expires_at
        .map(|at| format_admin_unix_timestamp(at.timestamp()));
    html! {
        div class="space-y-4" {
            div class="grid grid-cols-1 gap-3" {
                (data_field_text("Current custom status", &status_value(status)))
                @if let Some(expires_at) = &expires_at {
                    (data_field_text(if live.expired { "Expired" } else { "Expires" }, expires_at))
                }
            }
            @if live.expired {
                p class="text-sm text-neutral-600" {
                    "This status has expired and other users no longer see it, so there is nothing to clear."
                }
            } @else if form.can_clear {
                form method="post"
                    action=(form.action_url)
                    hx-post=(form.action_url)
                    hx-target="#flash-container"
                    hx-swap="none"
                    hx-push-url="false"
                    data-admin-refresh-on-success={"#" (CUSTOM_STATUS_ID)} {
                    (csrf_input(form.csrf_token))
                    div class="space-y-4" {
                        (basis_fields(&BasisFields {
                            decision: DecisionFields {
                                id_prefix: "clear-custom-status",
                                kind: EnforcementKindType::ProfileReset,
                                report_ids: form.report_ids,
                                messages: Some(&[]),
                                user_flags: form.user_flags,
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
                                    "The current status is saved as evidence before it is cleared. The cleared status is the fact, so evidence and a note to the user are optional."
                                }
                            },
                        }))
                        (form_actions(html! {
                            (submit_button("Clear custom status"))
                        }))
                    }
                }
            }
        }
    }
}
