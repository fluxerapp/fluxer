// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::{
    api::types::{PUBLIC_STATS_GRANULARITIES, PublicStatsConfigResponse},
    templates::{
        components::{
            badge::{BadgeVariant, badge},
            form::{Checkbox, form_actions, submit_button},
            section_card::section_card_with_description,
        },
        pages::instance_config::ConfigForm,
    },
};
use maud::{Markup, html};

pub(super) fn public_stats_section(
    base: &str,
    config_form: ConfigForm<'_>,
    public_stats: &PublicStatsConfigResponse,
) -> Markup {
    let status = if public_stats.enabled {
        ("On", BadgeVariant::Success)
    } else {
        ("Off", BadgeVariant::Default)
    };
    section_card_with_description(
        "Public statistics",
        "Lets anyone read how many people use this instance at /.well-known/fluxer-stats, in the \
         same format as fluxer.com. Only totals are shared, never usernames, IDs or anything about \
         communities.",
        html! {
            @if public_stats.available {
                form method="post" action={(base) "/instance-config?action=update_public_stats"} {
                    (config_form.fields())
                    div class="space-y-6" {
                        div class="flex flex-wrap items-center gap-2" {
                            (badge(status.0, status.1))
                        }
                        (Checkbox {
                            name: "public_stats_enabled",
                            value: "true",
                            label: "Share statistics",
                            checked: public_stats.enabled,
                            enabled: true,
                        }.render())
                        p class="text-xs text-neutral-500" {
                            "While this is on, the current number of users is always shared. \
                             It leaves out bots, system accounts, deleted and banned accounts, and paused accounts. \
                             The options below add more."
                        }

                        h3 class="text-sm font-semibold text-neutral-900" { "What to share" }
                        (Checkbox {
                            name: "public_stats_user_history",
                            value: "true",
                            label: "Number of users over time",
                            checked: public_stats.user_history,
                            enabled: true,
                        }.render())
                        (Checkbox {
                            name: "public_stats_signups",
                            value: "true",
                            label: "New accounts in each period",
                            checked: public_stats.signups,
                            enabled: true,
                        }.render())
                        p class="text-xs text-neutral-500" {
                            "On a small instance, the number of users or new accounts by minute or \
                             hour can show when a person you know joined or left. The current \
                             number of users is updated every minute, so someone who checks it \
                             often can see the same thing. Share only the day and month periods \
                             unless the instance is large."
                        }

                        h3 class="text-sm font-semibold text-neutral-900" { "Periods" }
                        div class="space-y-2" {
                            @for (value, label) in PUBLIC_STATS_GRANULARITIES {
                                (Checkbox {
                                    name: "public_stats_granularities",
                                    value,
                                    label,
                                    checked: public_stats.granularities.iter().any(|shared| shared == value),
                                    enabled: true,
                                }.render())
                            }
                        }
                        p class="text-xs text-neutral-500" {
                            "Minutes are kept for 7 days and the number of users by hour for 90 \
                             days. Days and months are kept for good."
                        }

                        (form_actions(html! {
                            (submit_button("Save public statistics"))
                        }))
                    }
                }
            } @else {
                p class="text-sm text-neutral-500" {
                    "Public statistics need the Postgres database. This instance uses Cassandra."
                }
            }
        },
    )
}
