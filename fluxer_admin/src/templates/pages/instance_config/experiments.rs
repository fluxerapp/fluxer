// SPDX-License-Identifier: AGPL-3.0-or-later

use super::{entry_count_hint, experiment_rollout_country_codes_field};
use crate::templates::pages::instance_config::ConfigForm;
use crate::{
    api::types::{
        DOMAIN_MIGRATION_DEFAULT_SALT, DomainMigrationConfigResponse,
        EXPERIMENT_MAX_TARGETED_USERS, FLUXER_VOICE_DEFAULT_USER_SALT,
        FLUXER_VOICE_DIRECT_ATTEMPTS_MAX_RANGE, FLUXER_VOICE_DIRECT_PROBE_MS_RANGE,
        FLUXER_VOICE_NATIVE_PLATFORMS, FLUXER_VOICE_ROOM_LIMIT_RANGE, FluxerVoiceConfigResponse,
        STAGE_CHANNELS_LIMITS, StageChannelsConfigResponse, VOICE_P2P_DEFAULT_SALT,
        VOICE_P2P_MAX_PARTICIPANTS_RANGE, VoiceP2pConfigResponse,
    },
    templates::components::{
        badge::{BadgeVariant, badge},
        form::{Checkbox, NumberField, form_actions, submit_button, text_input, textarea_input},
        section_card::section_card_with_description,
    },
};
use maud::{Markup, html};

fn targeted_ids_field(input: Markup, count: usize, hint: &str) -> Markup {
    html! {
        div class="flex flex-col gap-2" {
            (input)
            (entry_count_hint(count, EXPERIMENT_MAX_TARGETED_USERS))
            p class="text-xs text-neutral-500" { (hint) }
        }
    }
}

pub(super) fn domain_migration_section(
    base: &str,
    config_form: ConfigForm<'_>,
    domain_migration: &DomainMigrationConfigResponse,
) -> Markup {
    let status = if domain_migration.enabled {
        ("Live", BadgeVariant::Success)
    } else {
        ("Inert", BadgeVariant::Default)
    };
    let included_user_ids = domain_migration.included_user_ids.join("\n");
    let excluded_user_ids = domain_migration.excluded_user_ids.join("\n");
    section_card_with_description(
        "Domain Migration",
        "Moves web clients from the old web app origins in FLUXER_LEGACY_WEB_ORIGINS to their \
         new origins. Selected accounts copy their local data across and continue on the new \
         origin. Nothing happens while that setting is empty.",
        html! {
            form method="post" action={(base) "/instance-config?action=update_domain_migration"} {
                (config_form.fields())
                div class="space-y-6" {
                    div class="flex flex-wrap items-center gap-2" {
                        h3 class="text-sm font-semibold text-neutral-900" { "Master switch" }
                        (badge(status.0, status.1))
                        span class="text-xs text-neutral-500" {
                            "Config version " (domain_migration.config_version)
                        }
                    }
                    (Checkbox {
                        name: "domain_migration_enabled",
                        value: "true",
                        label: "Move selected web clients to the new origin",
                        checked: domain_migration.enabled,
                        enabled: true,
                    }.render())
                    p class="text-xs text-neutral-500" {
                        "Off is the safe state and the kill switch. With this unchecked no client \
                         starts a migration and clients that already migrated stop forwarding the \
                         legacy origin, so the rollout and targeting fields below have no effect at all."
                    }

                    h3 class="text-sm font-semibold text-neutral-900" { "Installed apps" }
                    (Checkbox {
                        name: "domain_migration_standalone_forwarding",
                        value: "true",
                        label: "Forward installed desktop web apps to the new origin",
                        checked: domain_migration.standalone_forwarding,
                        enabled: true,
                    }.render())
                    p class="text-xs text-neutral-500" {
                        "Leave this off until the manifest scope extension and the association file \
                         are live and verified. While it is off, installed Chromium desktop apps copy \
                         their data across but stay on the legacy origin and offer to install the new \
                         app. Installed mobile and Safari apps never forward either way."
                    }

                    h3 class="text-sm font-semibold text-neutral-900" { "Rollout" }
                    (NumberField {
                        name: "domain_migration_rollout_basis_points",
                        label: "Rollout (basis points)",
                        value: &domain_migration.rollout_basis_points.to_string(),
                        min: Some(0),
                        max: Some(10000),
                        step: "1",
                        helper: Some("Share of logged-in users bucketed into the migration, in basis points: 0 is nobody, 100 is 1%, 10000 is everybody."),
                        placeholder: None,
                    }.render())
                    (NumberField {
                        name: "domain_migration_anonymous_rollout_basis_points",
                        label: "Anonymous rollout (basis points)",
                        value: &domain_migration.anonymous_rollout_basis_points.to_string(),
                        min: Some(0),
                        max: Some(10000),
                        step: "1",
                        helper: Some("Share of logged-out devices sent to the new origin, in basis points. Each device is bucketed on its own random ID."),
                        placeholder: None,
                    }.render())
                    (experiment_rollout_country_codes_field(
                        "domain_migration_rollout_country_codes",
                        &domain_migration.rollout_country_codes,
                    ))
                    div class="flex flex-col gap-2" {
                        (text_input(
                            "domain_migration_rollout_salt",
                            "Rollout Salt",
                            &domain_migration.rollout_salt,
                            DOMAIN_MIGRATION_DEFAULT_SALT,
                        ))
                        p class="text-xs text-neutral-500" {
                            "Seeds the bucketing hash for users and devices. Changing it reshuffles \
                             which users and devices fall inside the percentages above. Leave it \
                             alone to keep the current cohort stable."
                        }
                    }
                    (targeted_ids_field(
                        textarea_input(
                            "domain_migration_included_user_ids",
                            "Always-on User IDs",
                            "1500000000000000001\n1500000000000000002",
                            &included_user_ids,
                            4,
                            false,
                        ),
                        domain_migration.included_user_ids.len(),
                        "One snowflake per line, or comma separated. These users are targeted \
                             regardless of the percentage above. IDs must contain 1 to 20 decimal \
                             digits. Invalid entries prevent the save. Blank entries and duplicate \
                             IDs are ignored.",
                    ))
                    div class="flex flex-col gap-2" {
                        (Checkbox {
                            name: "domain_migration_include_premium_users",
                            value: "true",
                            label: "Include premium users",
                            checked: domain_migration.include_premium_users,
                            enabled: true,
                        }.render())
                        p class="text-xs text-neutral-500" {
                            "Includes every account with active premium perks, regardless of the \
                             percentage above. The never-on list still wins."
                        }
                    }
                    (targeted_ids_field(
                        textarea_input(
                            "domain_migration_included_guild_ids",
                            "Always-on Guild IDs",
                            "1500000000000000005\n1500000000000000006",
                            &domain_migration.included_guild_ids.join("\n"),
                            4,
                            false,
                        ),
                        domain_migration.included_guild_ids.len(),
                        "Same format, with guild IDs. Every member of a listed guild is \
                             included regardless of the percentage above, unless the user is \
                             in the never-on list.",
                    ))
                    (targeted_ids_field(
                        textarea_input(
                            "domain_migration_excluded_user_ids",
                            "Never-on User IDs",
                            "1500000000000000003\n1500000000000000004",
                            &excluded_user_ids,
                            4,
                            false,
                        ),
                        domain_migration.excluded_user_ids.len(),
                        "Same format. Exclusion wins over both the always-on list and the \
                             percentage. It stops new migrations only. A user who already moved \
                             stays on the new origin.",
                    ))

                    (form_actions(html! {
                        (submit_button("Save Domain Migration Configuration"))
                    }))
                }
            }
        },
    )
}

pub(super) fn voice_p2p_section(
    base: &str,
    config_form: ConfigForm<'_>,
    voice_p2p: &VoiceP2pConfigResponse,
) -> Markup {
    let status = if voice_p2p.enabled {
        ("Live", BadgeVariant::Success)
    } else {
        ("Inert", BadgeVariant::Default)
    };
    let included_user_ids = voice_p2p.included_user_ids.join("\n");
    let excluded_user_ids = voice_p2p.excluded_user_ids.join("\n");
    section_card_with_description(
        "Peer-to-peer voice",
        "Lets selected users start small voice calls that connect the participants directly \
         instead of through the voice servers. A peer-to-peer call only moves to the voice \
         servers when a participant switches it or its region changes. With peer-to-peer calls \
         on in the Fluxer voice scopes, a call those scopes pick starts on the new voice system \
         instead.",
        html! {
            form method="post" action={(base) "/instance-config?action=update_voice_p2p"} {
                (config_form.fields())
                div class="space-y-6" {
                    div class="flex flex-wrap items-center gap-2" {
                        h3 class="text-sm font-semibold text-neutral-900" { "Master switch" }
                        (badge(status.0, status.1))
                        span class="text-xs text-neutral-500" {
                            "Config version " (voice_p2p.config_version)
                        }
                    }
                    (Checkbox {
                        name: "voice_p2p_enabled",
                        value: "true",
                        label: "Let the selected users start peer-to-peer calls",
                        checked: voice_p2p.enabled,
                        enabled: true,
                    }.render())
                    p class="text-xs text-neutral-500" {
                        "Off is the safe state and the kill switch. With this unchecked every new \
                         call uses the voice servers and a running peer-to-peer call accepts no \
                         new joins, so the rollout and targeting fields below have no effect at \
                         all. While it is on, the fields below select who can start a \
                         peer-to-peer call, and anyone who agrees to a direct connection can \
                         join one."
                    }

                    h3 class="text-sm font-semibold text-neutral-900" { "Call size" }
                    (NumberField {
                        name: "voice_p2p_max_participants",
                        label: "Maximum participants",
                        value: &voice_p2p.max_participants.to_string(),
                        min: Some(*VOICE_P2P_MAX_PARTICIPANTS_RANGE.start()),
                        max: Some(*VOICE_P2P_MAX_PARTICIPANTS_RANGE.end()),
                        step: "1",
                        helper: Some("Most participants a peer-to-peer call can hold, 2 through 4. Clients only offer a peer-to-peer call in a direct message or group with at most this many members, and a join past it is refused as full. Lowering it never removes anyone from a running call."),
                        placeholder: None,
                    }.render())

                    h3 class="text-sm font-semibold text-neutral-900" { "Rollout" }
                    (NumberField {
                        name: "voice_p2p_rollout_basis_points",
                        label: "Rollout (basis points)",
                        value: &voice_p2p.rollout_basis_points.to_string(),
                        min: Some(0),
                        max: Some(10000),
                        step: "1",
                        helper: Some("Share of users who can start peer-to-peer calls, in basis points: 0 is nobody, 100 is 1%, 10000 is everybody."),
                        placeholder: None,
                    }.render())
                    (experiment_rollout_country_codes_field(
                        "voice_p2p_rollout_country_codes",
                        &voice_p2p.rollout_country_codes,
                    ))
                    div class="flex flex-col gap-2" {
                        (text_input(
                            "voice_p2p_rollout_salt",
                            "Rollout Salt",
                            &voice_p2p.rollout_salt,
                            VOICE_P2P_DEFAULT_SALT,
                        ))
                        p class="text-xs text-neutral-500" {
                            "Seeds the bucketing hash. Changing it reshuffles which users fall \
                             inside the percentage above. Leave it alone to keep the current \
                             cohort stable."
                        }
                    }
                    (targeted_ids_field(
                        textarea_input(
                            "voice_p2p_included_user_ids",
                            "Always-on User IDs",
                            "1500000000000000001\n1500000000000000002",
                            &included_user_ids,
                            4,
                            false,
                        ),
                        voice_p2p.included_user_ids.len(),
                        "One snowflake per line, or comma separated. These users are targeted \
                             regardless of the percentage above. IDs must contain 1 to 20 decimal \
                             digits. Invalid entries prevent the save. Blank entries and duplicate \
                             IDs are ignored.",
                    ))
                    div class="flex flex-col gap-2" {
                        (Checkbox {
                            name: "voice_p2p_include_premium_users",
                            value: "true",
                            label: "Include premium users",
                            checked: voice_p2p.include_premium_users,
                            enabled: true,
                        }.render())
                        p class="text-xs text-neutral-500" {
                            "Includes every account with active premium perks, regardless of the \
                             percentage above. The never-on list still wins."
                        }
                    }
                    (targeted_ids_field(
                        textarea_input(
                            "voice_p2p_included_guild_ids",
                            "Always-on Guild IDs",
                            "1500000000000000005\n1500000000000000006",
                            &voice_p2p.included_guild_ids.join("\n"),
                            4,
                            false,
                        ),
                        voice_p2p.included_guild_ids.len(),
                        "Same format, with guild IDs. Every member of a listed guild is \
                             included regardless of the percentage above, unless the user is \
                             in the never-on list.",
                    ))
                    (targeted_ids_field(
                        textarea_input(
                            "voice_p2p_excluded_user_ids",
                            "Never-on User IDs",
                            "1500000000000000003\n1500000000000000004",
                            &excluded_user_ids,
                            4,
                            false,
                        ),
                        voice_p2p.excluded_user_ids.len(),
                        "Same format. Exclusion wins over both the always-on list and the \
                             percentage.",
                    ))

                    (form_actions(html! {
                        (submit_button("Save Peer-to-Peer Voice Configuration"))
                    }))
                }
            }
        },
    )
}

pub(super) fn stage_channels_section(
    base: &str,
    config_form: ConfigForm<'_>,
    stage_channels: &StageChannelsConfigResponse,
) -> Markup {
    let values: Vec<String> = STAGE_CHANNELS_LIMITS
        .iter()
        .map(|limit| stage_channels.limit(limit).to_string())
        .collect();
    let names: Vec<String> = STAGE_CHANNELS_LIMITS
        .iter()
        .map(|limit| format!("stage_channels_{}", limit.key))
        .collect();
    section_card_with_description(
        "Stage channels",
        "Limits that keep large stages cheap. Every community has stages unless it has \
         STAGE_CHANNELS_DISABLED. Large audiences spread over audience rooms when the relay is healthy.",
        html! {
            form method="post" action={(base) "/instance-config?action=update_stage_channels"} {
                (config_form.fields())
                div class="space-y-6" {
                    div class="grid grid-cols-1 gap-4 sm:grid-cols-2" {
                        @for (index, limit) in STAGE_CHANNELS_LIMITS.iter().enumerate() {
                            (NumberField {
                                name: &names[index],
                                label: limit.label,
                                value: &values[index],
                                min: Some(limit.min),
                                max: Some(limit.max),
                                step: "1",
                                helper: Some(limit.helper),
                                placeholder: None,
                            }.render())
                        }
                    }
                    (form_actions(html! {
                        (submit_button("Save"))
                    }))
                }
            }
        },
    )
}

const FLUXER_VOICE_HELP: &str = "Forced communities refuse phones, the Oxygen desktop app and old \
     apps, and updating the phone app does not help. Bots join only when their library supports \
     the new voice system. User bucket reach for calls: a 1:1 DM call is forced only when both \
     members are forced, so a bucket of p gives about p squared of 1:1 calls (10 % of users gives \
     about 1 % of calls) and p to the n for a group DM of n. Use forced_user_ids lists for a call \
     canary.";

const FLUXER_VOICE_ROOM_LIMIT_HINT: &str = "Leave empty for no limit. When set, 2 to 16,384. The \
     server's own limit per room still applies.";

fn room_limit_field(name: &str, label: &str, value: Option<u32>) -> Markup {
    let value = value.map(|limit| limit.to_string()).unwrap_or_default();
    NumberField {
        name,
        label,
        value: &value,
        min: Some(*FLUXER_VOICE_ROOM_LIMIT_RANGE.start()),
        max: Some(*FLUXER_VOICE_ROOM_LIMIT_RANGE.end()),
        step: "1",
        helper: Some(FLUXER_VOICE_ROOM_LIMIT_HINT),
        placeholder: Some("No limit"),
    }
    .render()
}

fn fluxer_voice_native_subsection(fluxer_voice: &FluxerVoiceConfigResponse) -> Markup {
    let native = &fluxer_voice.desktop_native;
    html! {
        div class="space-y-4 rounded-lg border border-neutral-200 p-4" {
            h3 class="text-sm font-semibold text-neutral-900" { "Native desktop engine" }
            p class="text-xs text-neutral-500" {
                "Selects which desktop app users on the new voice system run the native engine \
                 instead of the web engine."
            }
            (Checkbox {
                name: "fluxer_voice_native_enabled",
                value: "true",
                label: "Enabled",
                checked: native.enabled,
                enabled: true,
            }.render())
            div class="space-y-2" {
                @for (platform, label) in FLUXER_VOICE_NATIVE_PLATFORMS {
                    (Checkbox {
                        name: "fluxer_voice_native_platforms[]",
                        value: platform,
                        label,
                        checked: native.platforms.iter().any(|p| p.as_str() == *platform),
                        enabled: true,
                    }.render())
                }
                p class="text-xs text-neutral-500" { "Turn on one platform at a time. Windows last." }
            }
            (targeted_ids_field(
                textarea_input(
                    "fluxer_voice_native_forced_user_ids",
                    "Forced user IDs",
                    "1500000000000000001\n1500000000000000002",
                    &native.forced_user_ids.join("\n"),
                    4,
                    false,
                ),
                native.forced_user_ids.len(),
                "One snowflake per line, or comma separated. These users run the native engine on \
                     the platforms above regardless of the basis points below.",
            ))
            (NumberField {
                name: "fluxer_voice_native_user_basis_points",
                label: "User basis points",
                value: &native.user_basis_points.to_string(),
                min: Some(0),
                max: Some(10000),
                step: "1",
                helper: Some("Share of desktop app users on the platforms above who run the native engine: 0 is nobody, 100 is 1%, 10000 is everybody."),
                placeholder: None,
            }.render())
        }
    }
}

pub(super) fn fluxer_voice_section(
    base: &str,
    config_form: ConfigForm<'_>,
    fluxer_voice: &FluxerVoiceConfigResponse,
) -> Markup {
    let status = if fluxer_voice.enabled {
        ("Live", BadgeVariant::Success)
    } else {
        ("Inert", BadgeVariant::Default)
    };
    section_card_with_description(
        "New voice system",
        "Runs voice rooms of enrolled communities and users on the new voice system instead of \
         LiveKit. A community is enrolled by its FLUXER_VOICE feature or by the forced list below.",
        html! {
            form method="post" action={(base) "/instance-config?action=update_fluxer_voice"} {
                (config_form.fields())
                div class="space-y-6" {
                    div class="flex flex-wrap items-center gap-2" {
                        h3 class="text-sm font-semibold text-neutral-900" { "Master switch" }
                        (badge(status.0, status.1))
                        span class="text-xs text-neutral-500" {
                            "Config version " (fluxer_voice.config_version)
                        }
                    }
                    (Checkbox {
                        name: "fluxer_voice_enabled",
                        value: "true",
                        label: "Start new voice rooms of enrolled communities and users on the new voice system",
                        checked: fluxer_voice.enabled,
                        enabled: true,
                    }.render())
                    p class="text-xs text-neutral-500" { (FLUXER_VOICE_HELP) }

                    h3 class="text-sm font-semibold text-neutral-900" { "Soundboard" }
                    (Checkbox {
                        name: "fluxer_voice_soundboard_enabled",
                        value: "true",
                        label: "Turn on the guild soundboard and join sounds inside the new voice system",
                        checked: fluxer_voice.soundboard_enabled,
                        enabled: true,
                    }.render())
                    p class="text-xs text-neutral-500" {
                        "Needs Fluxer voice on. Soundboards then show only in communities with the \
                         FLUXER_VOICE feature or in the forced communities while those apply to \
                         their voice channels, for forced users while a user scope is on, and play \
                         only in calls on the new voice system. Everywhere else they are hidden and \
                         refused, stored sounds are kept, and calls keep the old entrance sounds. \
                         After a change, gateways get the stored sounds within about 30 seconds."
                    }

                    h3 class="text-sm font-semibold text-neutral-900" { "Scopes" }
                    div class="space-y-2" {
                        (Checkbox {
                            name: "fluxer_voice_scope_guild_voice",
                            value: "true",
                            label: "Forced communities apply to their voice channels",
                            checked: fluxer_voice.scope_guild_voice,
                            enabled: true,
                        }.render())
                        (Checkbox {
                            name: "fluxer_voice_scope_guild_voice_by_user",
                            value: "true",
                            label: "User targeting also applies to community voice channels the user starts",
                            checked: fluxer_voice.scope_guild_voice_by_user,
                            enabled: true,
                        }.render())
                        (Checkbox {
                            name: "fluxer_voice_scope_dm",
                            value: "true",
                            label: "User targeting applies to 1:1 DM calls",
                            checked: fluxer_voice.scope_dm,
                            enabled: true,
                        }.render())
                        (Checkbox {
                            name: "fluxer_voice_scope_group_dm",
                            value: "true",
                            label: "User targeting applies to group DM calls",
                            checked: fluxer_voice.scope_group_dm,
                            enabled: true,
                        }.render())
                        (Checkbox {
                            name: "fluxer_voice_scope_p2p",
                            value: "true",
                            label: "Peer-to-peer calls follow these scopes and run end-to-end encrypted on the new voice system",
                            checked: fluxer_voice.scope_p2p,
                            enabled: true,
                        }.render())
                        p class="text-xs text-neutral-500" {
                            "Off keeps every peer-to-peer call on the older peer-to-peer path. On, \
                             a peer-to-peer call that a scope above picks starts on the new voice \
                             system instead, and falls back to the older path only when the caller's \
                             app can't join it or no voice server can take it. Channels pinned to \
                             peer-to-peer stay on the older path unless direct mesh below is on."
                        }
                    }

                    h3 class="text-sm font-semibold text-neutral-900" { "Direct media" }
                    div class="space-y-2" {
                        (Checkbox {
                            name: "fluxer_voice_direct_enabled",
                            value: "true",
                            label: "Calls with two people on the desktop app send media directly between them",
                            checked: fluxer_voice.direct_enabled,
                            enabled: true,
                        }.render())
                        (Checkbox {
                            name: "fluxer_voice_direct_mesh",
                            value: "true",
                            label: "Voice channels pinned to peer-to-peer connect every member directly",
                            checked: fluxer_voice.direct_mesh,
                            enabled: true,
                        }.render())
                        (Checkbox {
                            name: "fluxer_voice_direct_relay_only",
                            value: "true",
                            label: "Direct media only uses relay servers, so people never learn each other's IP address",
                            checked: fluxer_voice.direct_relay_only,
                            enabled: true,
                        }.render())
                        p class="text-xs text-neutral-500" {
                            "This is the kill switch for direct media. Turning it off moves every direct \
                             call back to the voice server at once and disconnects members of pinned \
                             peer-to-peer channels. Needs the peer-to-peer scope above, and the \
                             peer-to-peer experiment assignment still applies: at least one person in the \
                             call must be assigned, and both must have agreed to peer-to-peer. Media stays \
                             end-to-end encrypted. A call with two people goes back to the voice server \
                             when the direct path fails, the server moves the call or a third person joins."
                        }
                        p class="text-xs text-neutral-500" {
                            "Browsers can't open a direct path, so a call with someone on the web stays \
                             on the voice server and shows that it does, and people on the web are asked \
                             to join pinned peer-to-peer channels from the desktop app."
                        }
                    }
                    div class="grid grid-cols-1 gap-4 md:grid-cols-2" {
                        (NumberField {
                            name: "fluxer_voice_direct_probe_ms",
                            label: "Direct connect timeout (ms)",
                            value: &fluxer_voice.direct_probe_ms.to_string(),
                            min: Some(*FLUXER_VOICE_DIRECT_PROBE_MS_RANGE.start()),
                            max: Some(*FLUXER_VOICE_DIRECT_PROBE_MS_RANGE.end()),
                            step: "100",
                            helper: Some("How long a direct path may take to connect before the call stays on the voice server."),
                            placeholder: None,
                        }.render())
                        (NumberField {
                            name: "fluxer_voice_direct_attempts_max",
                            label: "Direct attempts per call",
                            value: &fluxer_voice.direct_attempts_max.to_string(),
                            min: Some(*FLUXER_VOICE_DIRECT_ATTEMPTS_MAX_RANGE.start()),
                            max: Some(*FLUXER_VOICE_DIRECT_ATTEMPTS_MAX_RANGE.end()),
                            step: "1",
                            helper: Some("Failed direct attempts one call may make before it stays on the voice server."),
                            placeholder: None,
                        }.render())
                    }

                    h3 class="text-sm font-semibold text-neutral-900" { "Communities" }
                    (targeted_ids_field(
                        textarea_input(
                            "fluxer_voice_forced_guild_ids",
                            "Forced guild IDs",
                            "1500000000000000005\n1500000000000000006",
                            &fluxer_voice.forced_guild_ids.join("\n"),
                            4,
                            false,
                        ),
                        fluxer_voice.forced_guild_ids.len(),
                        "One snowflake per line, or comma separated. These communities are \
                             enrolled, the community itself and not its members.",
                    ))
                    (targeted_ids_field(
                        textarea_input(
                            "fluxer_voice_excluded_guild_ids",
                            "Excluded guild IDs",
                            "1500000000000000007\n1500000000000000008",
                            &fluxer_voice.excluded_guild_ids.join("\n"),
                            4,
                            false,
                        ),
                        fluxer_voice.excluded_guild_ids.len(),
                        "Same format. These communities are never forced. The FLUXER_VOICE feature \
                             still enrolls them.",
                    ))

                    h3 class="text-sm font-semibold text-neutral-900" { "Users" }
                    (targeted_ids_field(
                        textarea_input(
                            "fluxer_voice_forced_user_ids",
                            "Forced user IDs",
                            "1500000000000000001\n1500000000000000002",
                            &fluxer_voice.forced_user_ids.join("\n"),
                            4,
                            false,
                        ),
                        fluxer_voice.forced_user_ids.len(),
                        "One snowflake per line, or comma separated. These users are enrolled \
                             regardless of the basis points below.",
                    ))
                    (NumberField {
                        name: "fluxer_voice_forced_user_basis_points",
                        label: "Forced user basis points",
                        value: &fluxer_voice.forced_user_basis_points.to_string(),
                        min: Some(0),
                        max: Some(10000),
                        step: "1",
                        helper: Some("Share of users enrolled by bucket, in basis points: 0 is nobody, 100 is 1%, 10000 is everybody."),
                        placeholder: None,
                    }.render())
                    div class="flex flex-col gap-2" {
                        (text_input(
                            "fluxer_voice_user_salt",
                            "User Salt",
                            &fluxer_voice.user_salt,
                            FLUXER_VOICE_DEFAULT_USER_SALT,
                        ))
                        p class="text-xs text-neutral-500" {
                            "Seeds the user bucket. Changing it reshuffles which users fall inside \
                             the basis points above."
                        }
                    }
                    (targeted_ids_field(
                        textarea_input(
                            "fluxer_voice_excluded_user_ids",
                            "Excluded user IDs",
                            "1500000000000000003\n1500000000000000004",
                            &fluxer_voice.excluded_user_ids.join("\n"),
                            4,
                            false,
                        ),
                        fluxer_voice.excluded_user_ids.len(),
                        "Same format. These users are never forced.",
                    ))

                    h3 class="text-sm font-semibold text-neutral-900" { "Room limits" }
                    div class="grid grid-cols-1 gap-4 md:grid-cols-2" {
                        (room_limit_field("fluxer_voice_room_users_max", "Users per room", fluxer_voice.room_users_max))
                        (room_limit_field("fluxer_voice_room_connections_max", "Connections per room", fluxer_voice.room_connections_max))
                    }

                    (fluxer_voice_native_subsection(fluxer_voice))

                    (form_actions(html! {
                        (submit_button("Save New Voice System Configuration"))
                    }))
                }
            }
        },
    )
}
