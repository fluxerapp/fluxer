// SPDX-License-Identifier: AGPL-3.0-or-later

use super::parse_form_number;
use crate::{
    admin_flags::{FLUXER_VOICE_CONFIRM_BOTS_FIELD, fluxer_voice_bot_notice},
    api::{
        client::{AdminApiClient, ApiResultExt},
        types::{
            DomainMigrationConfigUpdateRequest, EXPERIMENT_MAX_ROLLOUT_COUNTRY_CODES,
            EXPERIMENT_MAX_TARGETED_USERS, ExperimentDeliveryConfigUpdateRequest,
            FLUXER_VOICE_NATIVE_PLATFORMS, FluxerVoiceConfigResponse,
            FluxerVoiceConfigUpdateRequest, FluxerVoiceDesktopNativeUpdateRequest,
            GuildFluxerVoiceReadiness, GuildVisitsConfigUpdateRequest, InstanceConfigUpdateRequest,
            PUBLIC_STATS_GRANULARITIES, PublicStatsConfigUpdateRequest, STAGE_CHANNELS_LIMITS,
            SelfAssignableRolesConfigUpdateRequest, StageChannelsConfigUpdateRequest,
            VOICE_P2P_MAX_PARTICIPANTS_RANGE, VoiceP2pConfigUpdateRequest,
        },
    },
    middleware::flash::FlashData,
    utils::{forms::MultiValueForm, snowflake::is_snowflake},
};

const EXPERIMENT_ROLLOUT_BASIS_POINTS_MAX: u32 = 10_000;
const EXPERIMENT_MAX_ROLLOUT_SALT_CHARS: usize = 64;
const EXPERIMENT_MIN_POLL_INTERVAL_SECONDS: u64 = 60;
const EXPERIMENT_MAX_POLL_INTERVAL_SECONDS: u64 = 86_400;
const EXPERIMENT_MAX_POLL_JITTER_PERCENT: u32 = 50;

fn parse_experiment_rollout_salt(
    form: &MultiValueForm,
    key: &str,
) -> Result<Option<String>, String> {
    let Some(raw) = form.first(key) else {
        return Ok(None);
    };
    let salt = raw.trim();
    if salt.is_empty() || salt.encode_utf16().count() > EXPERIMENT_MAX_ROLLOUT_SALT_CHARS {
        return Err(format!(
            "Rollout salt must be between 1 and {EXPERIMENT_MAX_ROLLOUT_SALT_CHARS} characters"
        ));
    }
    if !salt
        .bytes()
        .all(|byte| byte.is_ascii_graphic() || byte == b' ')
    {
        return Err("Rollout salt must use printable ASCII".to_owned());
    }
    Ok(Some(salt.to_owned()))
}

fn parse_experiment_user_ids(value: &str, label: &str) -> Result<Vec<String>, String> {
    let mut ids: Vec<String> = Vec::new();
    for (index, candidate) in value.split([',', '\n', '\r']).enumerate() {
        let candidate = candidate.trim();
        if candidate.is_empty() {
            continue;
        }
        if !is_snowflake(candidate) {
            return Err(format!(
                "{label} entry {} must contain 1 to 20 decimal digits",
                index + 1
            ));
        }
        if ids.iter().any(|existing| existing == candidate) {
            continue;
        }
        if ids.len() == EXPERIMENT_MAX_TARGETED_USERS {
            return Err(format!(
                "{label} must contain at most {EXPERIMENT_MAX_TARGETED_USERS} unique IDs"
            ));
        }
        ids.push(candidate.to_owned());
    }
    Ok(ids)
}

fn parse_experiment_country_codes(value: &str) -> Result<Vec<String>, String> {
    let mut codes: Vec<String> = Vec::new();
    let candidates = value
        .split(|character: char| character == ',' || character.is_whitespace())
        .filter(|candidate| !candidate.is_empty());
    for (index, candidate) in candidates.enumerate() {
        if candidate.len() != 2 || !candidate.bytes().all(|byte| byte.is_ascii_alphabetic()) {
            return Err(format!(
                "Rollout countries entry {} must be a two-letter country code",
                index + 1
            ));
        }
        let code = candidate.to_ascii_uppercase();
        if codes.contains(&code) {
            continue;
        }
        if codes.len() == EXPERIMENT_MAX_ROLLOUT_COUNTRY_CODES {
            return Err(format!(
                "Rollout countries must contain at most {EXPERIMENT_MAX_ROLLOUT_COUNTRY_CODES} unique codes"
            ));
        }
        codes.push(code);
    }
    Ok(codes)
}

pub(super) fn build_domain_migration_update(
    form: &MultiValueForm,
) -> Result<InstanceConfigUpdateRequest, String> {
    Ok(InstanceConfigUpdateRequest {
        domain_migration: Some(DomainMigrationConfigUpdateRequest {
            enabled: Some(form.bool_value("domain_migration_enabled")),
            rollout_basis_points: parse_form_number(
                form,
                "domain_migration_rollout_basis_points",
                "Rollout basis points",
                0,
                EXPERIMENT_ROLLOUT_BASIS_POINTS_MAX,
            )?,
            rollout_country_codes: Some(parse_experiment_country_codes(
                form.first("domain_migration_rollout_country_codes")
                    .unwrap_or_default(),
            )?),
            rollout_salt: parse_experiment_rollout_salt(form, "domain_migration_rollout_salt")?,
            included_user_ids: Some(parse_experiment_user_ids(
                form.first("domain_migration_included_user_ids")
                    .unwrap_or_default(),
                "Included user IDs",
            )?),
            included_guild_ids: Some(parse_experiment_user_ids(
                form.first("domain_migration_included_guild_ids")
                    .unwrap_or_default(),
                "Included guild IDs",
            )?),
            include_premium_users: Some(form.bool_value("domain_migration_include_premium_users")),
            excluded_user_ids: Some(parse_experiment_user_ids(
                form.first("domain_migration_excluded_user_ids")
                    .unwrap_or_default(),
                "Excluded user IDs",
            )?),
            anonymous_rollout_basis_points: parse_form_number(
                form,
                "domain_migration_anonymous_rollout_basis_points",
                "Anonymous rollout basis points",
                0,
                EXPERIMENT_ROLLOUT_BASIS_POINTS_MAX,
            )?,
            standalone_forwarding: Some(form.bool_value("domain_migration_standalone_forwarding")),
        }),
        ..Default::default()
    })
}

pub(super) fn build_voice_p2p_update(
    form: &MultiValueForm,
) -> Result<InstanceConfigUpdateRequest, String> {
    Ok(InstanceConfigUpdateRequest {
        voice_p2p: Some(VoiceP2pConfigUpdateRequest {
            enabled: Some(form.bool_value("voice_p2p_enabled")),
            rollout_basis_points: parse_form_number(
                form,
                "voice_p2p_rollout_basis_points",
                "Rollout basis points",
                0,
                EXPERIMENT_ROLLOUT_BASIS_POINTS_MAX,
            )?,
            rollout_country_codes: Some(parse_experiment_country_codes(
                form.first("voice_p2p_rollout_country_codes")
                    .unwrap_or_default(),
            )?),
            rollout_salt: parse_experiment_rollout_salt(form, "voice_p2p_rollout_salt")?,
            included_user_ids: Some(parse_experiment_user_ids(
                form.first("voice_p2p_included_user_ids")
                    .unwrap_or_default(),
                "Included user IDs",
            )?),
            included_guild_ids: Some(parse_experiment_user_ids(
                form.first("voice_p2p_included_guild_ids")
                    .unwrap_or_default(),
                "Included guild IDs",
            )?),
            include_premium_users: Some(form.bool_value("voice_p2p_include_premium_users")),
            excluded_user_ids: Some(parse_experiment_user_ids(
                form.first("voice_p2p_excluded_user_ids")
                    .unwrap_or_default(),
                "Excluded user IDs",
            )?),
            max_participants: parse_form_number(
                form,
                "voice_p2p_max_participants",
                "Maximum participants",
                *VOICE_P2P_MAX_PARTICIPANTS_RANGE.start(),
                *VOICE_P2P_MAX_PARTICIPANTS_RANGE.end(),
            )?,
        }),
        ..Default::default()
    })
}

fn parse_room_limit(
    form: &MultiValueForm,
    key: &str,
    label: &str,
) -> Result<Option<Option<u32>>, String> {
    let Some(raw) = form.first(key) else {
        return Ok(None);
    };
    let raw = raw.trim();
    if raw.is_empty() {
        return Ok(Some(None));
    }
    raw.parse::<u32>()
        .map(|limit| Some(Some(limit)))
        .map_err(|_| format!("{label} must be a whole number, or empty for no limit"))
}

fn ids_field(form: &MultiValueForm, key: &str, label: &str) -> Result<Option<Vec<String>>, String> {
    parse_experiment_user_ids(form.first(key).unwrap_or_default(), label).map(Some)
}

pub(super) fn build_fluxer_voice_update(
    form: &MultiValueForm,
) -> Result<InstanceConfigUpdateRequest, String> {
    let platforms = FLUXER_VOICE_NATIVE_PLATFORMS
        .iter()
        .map(|(platform, _)| *platform)
        .filter(|platform| {
            form.list_values("fluxer_voice_native_platforms[]")
                .iter()
                .any(|value| value == platform)
        })
        .map(str::to_owned)
        .collect();
    Ok(InstanceConfigUpdateRequest {
        fluxer_voice: Some(FluxerVoiceConfigUpdateRequest {
            enabled: Some(form.bool_value("fluxer_voice_enabled")),
            scope_guild_voice: Some(form.bool_value("fluxer_voice_scope_guild_voice")),
            scope_guild_voice_by_user: Some(
                form.bool_value("fluxer_voice_scope_guild_voice_by_user"),
            ),
            scope_dm: Some(form.bool_value("fluxer_voice_scope_dm")),
            scope_group_dm: Some(form.bool_value("fluxer_voice_scope_group_dm")),
            forced_guild_ids: ids_field(form, "fluxer_voice_forced_guild_ids", "Forced guild IDs")?,
            excluded_guild_ids: ids_field(
                form,
                "fluxer_voice_excluded_guild_ids",
                "Excluded guild IDs",
            )?,
            forced_user_ids: ids_field(form, "fluxer_voice_forced_user_ids", "Forced user IDs")?,
            forced_user_basis_points: parse_form_number(
                form,
                "fluxer_voice_forced_user_basis_points",
                "Forced user basis points",
                0,
                EXPERIMENT_ROLLOUT_BASIS_POINTS_MAX,
            )?,
            user_salt: parse_experiment_rollout_salt(form, "fluxer_voice_user_salt")?,
            excluded_user_ids: ids_field(
                form,
                "fluxer_voice_excluded_user_ids",
                "Excluded user IDs",
            )?,
            room_users_max: parse_room_limit(
                form,
                "fluxer_voice_room_users_max",
                "Users per room",
            )?,
            room_connections_max: parse_room_limit(
                form,
                "fluxer_voice_room_connections_max",
                "Connections per room",
            )?,
            soundboard_enabled: Some(form.bool_value("fluxer_voice_soundboard_enabled")),
            desktop_native: Some(FluxerVoiceDesktopNativeUpdateRequest {
                enabled: Some(form.bool_value("fluxer_voice_native_enabled")),
                platforms: Some(platforms),
                forced_user_ids: ids_field(
                    form,
                    "fluxer_voice_native_forced_user_ids",
                    "Native forced user IDs",
                )?,
                user_basis_points: parse_form_number(
                    form,
                    "fluxer_voice_native_user_basis_points",
                    "Native user basis points",
                    0,
                    EXPERIMENT_ROLLOUT_BASIS_POINTS_MAX,
                )?,
            }),
        }),
        ..Default::default()
    })
}

const FORCED_GUILD_BOT_CHECKS_MAX: usize = 25;

fn added_forced_guilds<'a>(
    update: &'a InstanceConfigUpdateRequest,
    current: &'a FluxerVoiceConfigResponse,
) -> Vec<&'a str> {
    let Some(section) = update.fluxer_voice.as_ref() else {
        return Vec::new();
    };
    let forced = section
        .forced_guild_ids
        .as_deref()
        .unwrap_or(&current.forced_guild_ids);
    let excluded = section
        .excluded_guild_ids
        .as_deref()
        .unwrap_or(&current.excluded_guild_ids);
    let mut added: Vec<&str> = Vec::new();
    for id in forced.iter().map(String::as_str) {
        if !excluded.iter().any(|excluded_id| excluded_id == id)
            && !effectively_forced(current, id)
            && !added.contains(&id)
        {
            added.push(id);
        }
    }
    added
}

fn effectively_forced(config: &FluxerVoiceConfigResponse, guild_id: &str) -> bool {
    config.forced_guild_ids.iter().any(|id| id == guild_id)
        && !config.excluded_guild_ids.iter().any(|id| id == guild_id)
}

fn bot_refusal_flash(message: String) -> FlashData {
    FlashData::error(message.clone()).with_field_error(FLUXER_VOICE_CONFIRM_BOTS_FIELD, message)
}

fn too_many_forced_guild_checks(added: &[&str]) -> Option<String> {
    (added.len() > FORCED_GUILD_BOT_CHECKS_MAX).then(|| {
        format!(
            "{} new forced communities need a bot count, and one save counts at most {FORCED_GUILD_BOT_CHECKS_MAX}. Add fewer at a time, or tick the bot confirmation.",
            added.len()
        )
    })
}

fn forced_guild_bot_refusal(
    notices: &[(&str, Option<GuildFluxerVoiceReadiness>)],
) -> Option<String> {
    let lines: Vec<String> = notices
        .iter()
        .filter_map(|(guild_id, readiness)| {
            fluxer_voice_bot_notice(readiness.as_ref())
                .map(|notice| format!("{guild_id}: {notice}"))
        })
        .collect();
    if lines.is_empty() {
        return None;
    }
    Some(format!(
        "{} Tick the bot confirmation to add these communities.",
        lines.join(" ")
    ))
}

pub(super) async fn check_forced_guild_bots(
    client: &AdminApiClient,
    form: &MultiValueForm,
    update: &InstanceConfigUpdateRequest,
) -> Result<(), FlashData> {
    if form.bool_value(FLUXER_VOICE_CONFIRM_BOTS_FIELD) {
        return Ok(());
    }
    let current = client
        .get_instance_config()
        .await
        .map(|config| config.fluxer_voice)
        .map_err(|error| {
            tracing::warn!(%error, "admin API request failed: load fluxer_voice config");
            FlashData::error("Failed to load the current forced communities")
        })?;
    let added = added_forced_guilds(update, &current);
    if let Some(message) = too_many_forced_guild_checks(&added) {
        return Err(bot_refusal_flash(message));
    }
    let mut readiness = Vec::new();
    for guild_id in added {
        let result = client
            .get_guild_fluxer_voice_readiness(guild_id)
            .await
            .log_error("load fluxer_voice readiness");
        readiness.push((guild_id, result));
    }
    forced_guild_bot_refusal(&readiness).map_or(Ok(()), |message| Err(bot_refusal_flash(message)))
}

pub(super) fn build_guild_visits_update(
    form: &MultiValueForm,
) -> Result<InstanceConfigUpdateRequest, String> {
    Ok(InstanceConfigUpdateRequest {
        guild_visits: Some(GuildVisitsConfigUpdateRequest {
            enabled: Some(form.bool_value("guild_visits_enabled")),
            user_basis_points: parse_form_number(
                form,
                "guild_visits_user_basis_points",
                "Rollout basis points",
                0,
                EXPERIMENT_ROLLOUT_BASIS_POINTS_MAX,
            )?,
            user_salt: parse_experiment_rollout_salt(form, "guild_visits_user_salt")?,
            included_user_ids: Some(parse_experiment_user_ids(
                form.first("guild_visits_included_user_ids")
                    .unwrap_or_default(),
                "Included user IDs",
            )?),
            excluded_user_ids: Some(parse_experiment_user_ids(
                form.first("guild_visits_excluded_user_ids")
                    .unwrap_or_default(),
                "Excluded user IDs",
            )?),
        }),
        ..Default::default()
    })
}

pub(super) fn build_self_assignable_roles_update(
    form: &MultiValueForm,
) -> Result<InstanceConfigUpdateRequest, String> {
    Ok(InstanceConfigUpdateRequest {
        self_assignable_roles: Some(SelfAssignableRolesConfigUpdateRequest {
            enabled: Some(form.bool_value("self_assignable_roles_enabled")),
            user_basis_points: parse_form_number(
                form,
                "self_assignable_roles_user_basis_points",
                "Rollout basis points",
                0,
                EXPERIMENT_ROLLOUT_BASIS_POINTS_MAX,
            )?,
            user_salt: parse_experiment_rollout_salt(form, "self_assignable_roles_user_salt")?,
            included_user_ids: Some(parse_experiment_user_ids(
                form.first("self_assignable_roles_included_user_ids")
                    .unwrap_or_default(),
                "Included user IDs",
            )?),
            included_guild_ids: Some(parse_experiment_user_ids(
                form.first("self_assignable_roles_included_guild_ids")
                    .unwrap_or_default(),
                "Included guild IDs",
            )?),
            excluded_user_ids: Some(parse_experiment_user_ids(
                form.first("self_assignable_roles_excluded_user_ids")
                    .unwrap_or_default(),
                "Excluded user IDs",
            )?),
        }),
        ..Default::default()
    })
}

pub(super) fn build_public_stats_update(form: &MultiValueForm) -> InstanceConfigUpdateRequest {
    let shared = form.values("public_stats_granularities");
    InstanceConfigUpdateRequest {
        public_stats: Some(PublicStatsConfigUpdateRequest {
            enabled: Some(form.bool_value("public_stats_enabled")),
            user_history: Some(form.bool_value("public_stats_user_history")),
            signups: Some(form.bool_value("public_stats_signups")),
            granularities: Some(
                PUBLIC_STATS_GRANULARITIES
                    .iter()
                    .filter(|(value, _)| shared.iter().any(|selected| selected == value))
                    .map(|(value, _)| (*value).to_owned())
                    .collect(),
            ),
        }),
        ..Default::default()
    }
}

pub(super) fn build_stage_channels_update(
    form: &MultiValueForm,
) -> Result<InstanceConfigUpdateRequest, String> {
    let mut limits = std::collections::BTreeMap::new();
    for limit in STAGE_CHANNELS_LIMITS {
        let key = format!("stage_channels_{}", limit.key);
        if let Some(value) = parse_form_number(form, &key, limit.label, limit.min, limit.max)? {
            limits.insert(limit.key, value);
        }
    }
    Ok(InstanceConfigUpdateRequest {
        stage_channels: Some(StageChannelsConfigUpdateRequest { limits }),
        ..Default::default()
    })
}

pub(super) fn build_experiment_delivery_update(
    form: &MultiValueForm,
) -> Result<InstanceConfigUpdateRequest, String> {
    Ok(InstanceConfigUpdateRequest {
        experiment_delivery: Some(ExperimentDeliveryConfigUpdateRequest {
            poll_interval_seconds: parse_form_number(
                form,
                "experiment_delivery_poll_interval_seconds",
                "Poll interval",
                EXPERIMENT_MIN_POLL_INTERVAL_SECONDS,
                EXPERIMENT_MAX_POLL_INTERVAL_SECONDS,
            )?,
            poll_jitter_percent: parse_form_number(
                form,
                "experiment_delivery_poll_jitter_percent",
                "Poll jitter",
                0,
                EXPERIMENT_MAX_POLL_JITTER_PERCENT,
            )?,
        }),
        ..Default::default()
    })
}
