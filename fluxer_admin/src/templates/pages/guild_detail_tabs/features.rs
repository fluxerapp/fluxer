// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::admin_flags::{
    DEPRECATED_GUILD_FEATURES, FLUXER_VOICE, FLUXER_VOICE_CONFIRM_BOTS_FIELD, GUILD_FEATURES,
    PLANNED_JOIN_WAVES,
};
use crate::{
    acl,
    api::types::{FluxerVoiceConfigResponse, GuildDetailInfo},
    config::AdminConfig,
    templates::components::{
        form::{
            Checkbox, FORM_INPUT_CLASS, csrf_input, form_actions, form_field_group,
            refusal_confirmation, submit_button,
        },
        page_container::card_with_header,
    },
};
use maud::{Markup, html};

const HOSTED_ONLY: &[&str] = &["VIP_VOICE"];

const FLUXER_VOICE_DESCRIPTION: &str = "Needs a registered Fluxer voice server. New calls in every \
     voice channel of this community use it while its master switch is on in the instance config, \
     except peer-to-peer calls. The mobile apps, Fluxer Oxygen, old desktop app versions, Safari \
     before 26.4, Firefox for Android and bots can't join them.";

const FLUXER_VOICE_BOT_CHECK: &str = "Bots can't join its voice channels on the new voice system. \
     Saving with FLUXER_VOICE selected counts this community's bots first and stops if it finds any.";

#[derive(Default)]
pub struct FluxerVoiceFeatureContext {
    pub config: Option<FluxerVoiceConfigResponse>,
}

fn fluxer_voice_room_limit(config: &FluxerVoiceConfigResponse) -> String {
    match (config.room_users_max, config.room_connections_max) {
        (None, None) => "No limit (the server's measured maximum per room applies)".to_owned(),
        (Some(users), None) => format!("{users} users per room"),
        (None, Some(connections)) => format!("{connections} connections per room"),
        (Some(users), Some(connections)) => {
            format!("{users} users and {connections} connections per room")
        }
    }
}

fn fluxer_voice_details(guild: &GuildDetailInfo, context: &FluxerVoiceFeatureContext) -> Markup {
    let granted = guild.features.iter().any(|f| f == FLUXER_VOICE);
    html! {
        div class="ml-6 space-y-2" {
            p class="text-xs text-neutral-500" { (FLUXER_VOICE_DESCRIPTION) }
            @if let Some(config) = &context.config {
                p class="text-xs text-neutral-700" {
                    "Room limit: " (fluxer_voice_room_limit(config))
                }
            }
            @if !granted {
                p class="text-sm text-amber-700" { (FLUXER_VOICE_BOT_CHECK) }
                (refusal_confirmation(
                    FLUXER_VOICE_CONFIRM_BOTS_FIELD,
                    "Grant it anyway. Bots in this community lose voice.",
                ))
            }
        }
    }
}

fn planned_join_waves_end(guild: &GuildDetailInfo) -> Option<String> {
    if !guild.features.iter().any(|f| f == PLANNED_JOIN_WAVES) {
        return None;
    }
    Some(match guild.planned_join_waves_until.as_deref() {
        Some(until) => format!(
            "Planned join waves end on {} UTC.",
            until.chars().take(16).collect::<String>().replace('T', " ")
        ),
        None => "Planned join waves are permanent.".to_owned(),
    })
}

fn feature_label(feature: &str) -> String {
    if DEPRECATED_GUILD_FEATURES.contains(&feature) {
        format!("{feature} (deprecated, no longer enforced)")
    } else {
        feature.to_owned()
    }
}

pub fn features_tab(
    config: &AdminConfig,
    guild: &GuildDetailInfo,
    csrf_token: &str,
    admin_acls: &[String],
    fluxer_voice: &FluxerVoiceFeatureContext,
) -> Markup {
    let can_edit = acl::has_permission(admin_acls, acl::GUILD_UPDATE_FEATURES);

    let filtered;
    let features_list: &[&str] = if config.self_hosted {
        filtered = filtered_features();
        filtered.as_slice()
    } else {
        GUILD_FEATURES
    };

    if !can_edit {
        return features_tab_readonly(guild, features_list);
    }

    let base = &config.base_path;
    let custom: Vec<&str> = guild
        .features
        .iter()
        .filter(|f| !features_list.contains(&f.as_str()))
        .map(String::as_str)
        .collect();
    let waves_until_value: String = guild
        .planned_join_waves_until
        .as_deref()
        .map(|until| until.chars().take(16).collect())
        .unwrap_or_default();
    html! {
        div class="space-y-6" {
            (card_with_header("Guild Features", html! {
                p class="mb-4 text-sm text-neutral-500" {
                    "Select which features are enabled for this guild."
                }
                form method="post" id="features-form"
                    action={(base) "/guilds/" (guild.id) "?action=update_features&tab=features"} {
                    (csrf_input(csrf_token))
                    div class="space-y-3" {
                        @for &feature in features_list {
                            (Checkbox {
                                name: "features[]",
                                value: feature,
                                label: &feature_label(feature),
                                checked: guild.features.iter().any(|f| f == feature),
                                enabled: true,
                            }.render())
                            @if feature == FLUXER_VOICE {
                                (fluxer_voice_details(guild, fluxer_voice))
                            }
                        }
                    }
                    div class="mt-6 border-t border-neutral-200 pt-6 space-y-2" {
                        @if let Some(end) = planned_join_waves_end(guild) {
                            p class="text-sm text-neutral-700" { (end) }
                        }
                        (form_field_group(
                            "Planned join waves end (UTC, optional)",
                            "planned_join_waves_until",
                            false,
                            None,
                            Some("Used only while PLANNED_JOIN_WAVES is selected. Leave it empty to keep the \
                                  feature on with no end date. When the date passes, the feature is \
                                  removed automatically."),
                            html! {
                                input type="datetime-local" id="planned_join_waves_until"
                                    name="planned_join_waves_until" value=(waves_until_value)
                                    class=(FORM_INPUT_CLASS);
                            },
                        ))
                    }
                    div class="mt-6 border-t border-neutral-200 pt-6 space-y-2" {
                        label class="block text-sm font-medium text-neutral-700" {
                            "Custom Features"
                        }
                        p class="text-xs text-neutral-500 mb-2" {
                            "Enter custom feature strings separated by commas"
                        }
                        input type="text" name="custom_features"
                            placeholder="CUSTOM_FEATURE_1, CUSTOM_FEATURE_2"
                            value=(custom.join(", "))
                            class="block w-full rounded-md border border-neutral-300 \
                                   px-3 py-2 text-sm shadow-sm \
                                   focus:border-brand-primary focus:outline-none \
                                   focus:ring-1 focus:ring-brand-primary";
                    }
                    div class="mt-6 border-t border-neutral-200 pt-6" {
                        (form_actions(html! {
                        (submit_button("Save Changes"))
                        }))
                    }
                }
            }))
        }
    }
}

fn features_tab_readonly(guild: &GuildDetailInfo, features_list: &[&str]) -> Markup {
    let enabled: Vec<&str> = features_list
        .iter()
        .filter(|f| guild.features.iter().any(|g| g == **f))
        .copied()
        .collect();
    let custom: Vec<&str> = guild
        .features
        .iter()
        .filter(|f| !features_list.contains(&f.as_str()))
        .map(String::as_str)
        .collect();
    html! {
        div class="space-y-6" {
            (card_with_header("Guild Features", html! {
                p class="mb-4 text-sm text-neutral-500" {
                    "You do not have permission to edit guild features."
                }
                div class="flex flex-wrap gap-2" {
                    @for feature in &enabled {
                        span class="inline-flex items-center rounded-full bg-green-100 \
                                    px-2.5 py-0.5 text-xs font-medium text-green-800" {
                            (feature_label(feature))
                        }
                    }
                    @for feature in &custom {
                        span class="inline-flex items-center rounded-full bg-blue-100 \
                                    px-2.5 py-0.5 text-xs font-medium text-blue-800" {
                            (feature)
                        }
                    }
                    @if enabled.is_empty() && custom.is_empty() {
                        p class="text-sm text-neutral-500" {
                            "No features enabled."
                        }
                    }
                }
                @if let Some(end) = planned_join_waves_end(guild) {
                    p class="mt-4 text-sm text-neutral-700" { (end) }
                }
            }))
        }
    }
}

fn filtered_features() -> Vec<&'static str> {
    GUILD_FEATURES
        .iter()
        .filter(|f| !HOSTED_ONLY.contains(f))
        .copied()
        .collect()
}
