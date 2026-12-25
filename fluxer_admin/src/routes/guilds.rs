// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::{
    admin_flags::{
        FLUXER_VOICE, FLUXER_VOICE_CONFIRM_BOTS_FIELD, PLANNED_JOIN_WAVES, fluxer_voice_bot_notice,
    },
    api::{
        client::{AdminApiClient, ApiResultExt},
        generated::types::CommunityRemovalBasis,
        types::GuildFluxerVoiceReadiness,
    },
    middleware::{
        auth::AuthContext,
        csrf,
        flash::{self, FlashData},
        htmx,
    },
    routes::guild_tabs,
    state::AppState,
    templates::{
        self,
        components::enforcement_fields::{BasisSubmission, basis_from_form},
    },
    utils::forms::MultiValueForm,
};
use axum::{
    Router,
    extract::{Path, Query, Request, State},
    http::HeaderMap,
    response::{Html, IntoResponse, Response},
    routing::get,
};
use serde::Deserialize;
use std::collections::BTreeSet;

#[derive(Deserialize)]
struct GuildListQuery {
    q: Option<String>,
    ids: Option<String>,
    limit: Option<u32>,
    page: Option<u32>,
}

#[derive(Deserialize)]
struct GuildDetailQuery {
    tab: Option<String>,
    page: Option<u32>,
    reports_page: Option<u32>,
    before: Option<String>,
    badge_q: Option<String>,
    badge_pick: Option<String>,
}

#[derive(Deserialize)]
struct ActionQuery {
    action: Option<String>,
    tab: Option<String>,
}

pub fn router() -> Router<AppState> {
    Router::new()
        .route("/guilds", get(guilds_list))
        .route(
            "/guilds/{guild_id}",
            get(guild_detail).post(guild_detail_post),
        )
        .route("/guilds/{guild_id}/tabs/{tab}", get(guild_tab))
}

async fn guilds_list(
    State(state): State<AppState>,
    headers: HeaderMap,
    auth: axum::Extension<AuthContext>,
    Query(query): Query<GuildListQuery>,
) -> Response {
    let config = state.config();
    let params = templates::pages::guilds_list::GuildsListParams::from_query(
        query.q,
        query.ids,
        query.limit,
        query.page,
    );
    let is_results_fragment = htmx::targets(&headers, "guilds-results");

    let client = AdminApiClient::new(state.http_client(), config, &auth.0.session);
    let results = if params.has_id_lookup() {
        let mut guilds = Vec::new();
        for guild_id in &params.requested_ids {
            match client.lookup_guild(guild_id).await {
                Ok(Some(guild)) => guilds.push(guild.into()),
                Ok(None) => {}
                Err(error) => {
                    tracing::warn!(%error, guild_id, "admin API request failed: lookup guild by id");
                }
            }
        }
        Some((guilds, params.requested_ids.len() as u64))
    } else if params.has_search() {
        let offset = u64::from(params.page) * u64::from(params.limit);
        client
            .search_guilds(params.search_query(), params.limit, offset)
            .await
            .log_error("search guilds")
            .map(|response| (response.guilds, response.total))
    } else {
        None
    };
    let result_guilds = results.as_ref().map(|result| result.0.as_slice());
    let total = results.as_ref().map(|result| result.1);

    let markup = templates::pages::guilds_list::guilds_list_page(
        config,
        &auth.0,
        &params,
        result_guilds,
        total,
        is_results_fragment,
    );
    Html(markup.into_string()).into_response()
}

async fn guild_detail(
    State(state): State<AppState>,
    headers: HeaderMap,
    auth: axum::Extension<AuthContext>,
    Path(guild_id): Path<String>,
    Query(query): Query<GuildDetailQuery>,
    request: Request,
) -> Response {
    let config = state.config();
    let is_detail_fragment = htmx::targets(&headers, "main-content");
    let active_tab = normalize_guild_tab(query.tab.as_deref().unwrap_or("overview"));
    let csrf_token = csrf::get_csrf_token(&request);

    let client = AdminApiClient::new(state.http_client(), config, &auth.0.session);
    let lookup = client.lookup_guild(&guild_id).await;
    let load_failed = lookup.is_err();
    let guild = lookup.log_error("load guild detail").flatten();

    let tq = to_tab_query(&query);
    let admin_acls = auth.0.acls();
    let username_sign_in = state.account_identity(&client).await.is_username();
    let tab_body = if let Some(guild) = guild.as_ref() {
        guild_tabs::render(
            &client,
            config,
            &csrf_token,
            &guild_id,
            active_tab,
            &tq,
            admin_acls,
        )
        .await
        .or_else(|| {
            Some(templates::pages::guild_detail::simple_tab_content(
                config,
                guild,
                active_tab,
                &csrf_token,
                admin_acls,
                username_sign_in,
            ))
        })
    } else {
        None
    };

    let markup = templates::pages::guild_detail::guild_detail_with_tab(
        config,
        &auth.0,
        guild.as_ref(),
        &guild_id,
        active_tab,
        tab_body,
        is_detail_fragment,
        username_sign_in,
        load_failed,
    );
    Html(markup.into_string()).into_response()
}

async fn guild_detail_post(
    State(state): State<AppState>,
    auth: axum::Extension<AuthContext>,
    Path(guild_id): Path<String>,
    Query(aq): Query<ActionQuery>,
    request: Request,
) -> Response {
    let config = state.config();
    let base = &config.base_path;
    let tab = aq.tab.as_deref().unwrap_or("overview");
    let form = match MultiValueForm::from_request(request).await {
        Some(form) => form,
        None => {
            return flash::redirect_error(
                config,
                &format!("{base}/guilds/{guild_id}"),
                "Invalid form data",
            );
        }
    };
    let client = AdminApiClient::new(state.http_client(), config, &auth.0.session);
    let action = aq.action.as_deref().unwrap_or("");
    let flash = dispatch_guild_action(&client, &guild_id, action, &form).await;
    let redirect = if tab == "overview" {
        format!("{base}/guilds/{guild_id}")
    } else {
        format!("{base}/guilds/{guild_id}?tab={tab}")
    };
    flash::redirect_with_flash(&redirect, flash, config.secure_cookies())
}

async fn dispatch_guild_action(
    client: &AdminApiClient,
    guild_id: &str,
    action: &str,
    form: &MultiValueForm,
) -> FlashData {
    let get = |k: &str| form.clean(k);
    match action {
        "update_features" => {
            let (add_features, remove_features, planned_join_waves_until) = if form
                .contains_key("features[]")
                || form.contains_key("features")
                || form.contains_key("custom_features")
            {
                let desired = unique_strings(
                    form.list_values_any(&["features[]", "features"])
                        .into_iter()
                        .chain(form.list_values("custom_features"))
                        .collect(),
                );
                let current = match client.lookup_guild(guild_id).await {
                    Ok(Some(guild)) => guild.features,
                    Ok(None) => {
                        return FlashData::error("Guild not found");
                    }
                    Err(error) => {
                        tracing::warn!(%error, guild_id, "admin API request failed: load guild features");
                        return FlashData::error("Failed to load current guild features");
                    }
                };
                let desired_set: BTreeSet<&str> = desired.iter().map(String::as_str).collect();
                let current_set: BTreeSet<&str> = current.iter().map(String::as_str).collect();
                let add_features = desired
                    .iter()
                    .filter(|feature| !current_set.contains(feature.as_str()))
                    .cloned()
                    .collect();
                let remove_features = current
                    .iter()
                    .filter(|feature| !desired_set.contains(feature.as_str()))
                    .cloned()
                    .collect();
                let planned_join_waves_until = if desired_set.contains(PLANNED_JOIN_WAVES) {
                    match parse_planned_join_waves_until(form) {
                        Ok(until) => Some(until),
                        Err(message) => return FlashData::error(message),
                    }
                } else {
                    None
                };
                (add_features, remove_features, planned_join_waves_until)
            } else {
                (
                    form.list_values_any(&["add_features[]", "add_features"]),
                    form.list_values_any(&["remove_features[]", "remove_features"]),
                    None,
                )
            };
            if needs_fluxer_voice_bot_check(&add_features, form) {
                let readiness = client
                    .get_guild_fluxer_voice_readiness(guild_id)
                    .await
                    .log_error("load fluxer_voice readiness");
                if let Some(flash) = fluxer_voice_bot_refusal(readiness.as_ref()) {
                    return flash;
                }
            }
            action_result(
                client
                    .update_guild_features(
                        guild_id,
                        &add_features,
                        &remove_features,
                        planned_join_waves_until.as_ref().map(Option::as_deref),
                    )
                    .await,
                "Guild features updated",
                "Failed to update guild features",
            )
        }
        "update_badges" => action_result(
            client
                .update_guild_badges(
                    guild_id,
                    &form.list_values_any(&["badge_ids[]", "badge_ids"]),
                )
                .await,
            "Guild badges updated",
            "Failed to update guild badges",
        ),
        "clear_fields" => {
            let fields = form.list_values_any(&["fields[]", "fields"]);
            action_result(
                client.clear_guild_fields(guild_id, &fields).await,
                "Guild fields cleared",
                "Failed to clear guild fields",
            )
        }
        "clear_role_icon" => {
            let Some(role_id) = get("role_id") else {
                return FlashData::error("Role ID is required");
            };
            action_result(
                client.clear_guild_role_icon(guild_id, &role_id).await,
                "Role icon cleared",
                "Failed to clear role icon",
            )
        }
        "update_name" => {
            let Some(name) = get("name") else {
                return FlashData::error("Guild name is required");
            };
            action_result(
                client.update_guild_name(guild_id, &name).await,
                "Guild name updated",
                "Failed to update guild name",
            )
        }
        "update_vanity" => {
            let vanity = get("vanity_url_code");
            action_result(
                client
                    .update_guild_vanity(guild_id, vanity.as_deref())
                    .await,
                "Guild vanity URL updated",
                "Failed to update guild vanity URL",
            )
        }
        "transfer_ownership" => {
            let Some(new_owner) = get("new_owner_id") else {
                return FlashData::error("New owner user ID is required");
            };
            action_result(
                client.transfer_guild_ownership(guild_id, &new_owner).await,
                "Guild ownership transferred",
                "Failed to transfer guild ownership",
            )
        }
        "reload" => action_result(
            client.reload_guild(guild_id).await,
            "Guild reload requested",
            "Failed to reload guild",
        ),
        "shutdown" => action_result(
            client.shutdown_guild(guild_id).await,
            "Guild shutdown requested",
            "Failed to shut down guild",
        ),
        "delete_guild" => remove_community(client, guild_id, form).await,
        "update_settings" => {
            let mut settings = serde_json::Map::new();
            for key in &[
                "verification_level",
                "mfa_level",
                "explicit_content_filter",
                "default_message_notifications",
                "disabled_operations",
                "max_stage_video_channel_users",
            ] {
                let value = match form.parse_value::<i64>(key) {
                    Ok(value) => value,
                    Err(_) => return FlashData::error(format!("Invalid {key} value")),
                };
                if let Some(value) = value {
                    settings.insert(key.to_string(), serde_json::json!(value));
                }
            }
            if form.contains_key("nsfw_submitted") {
                settings.insert(
                    "nsfw".to_string(),
                    serde_json::json!(form.bool_value("nsfw")),
                );
            }
            if form.contains_key("content_warning_submitted") {
                let level = if form.bool_value("content_warning_level") {
                    1
                } else {
                    0
                };
                settings.insert(
                    "content_warning_level".to_string(),
                    serde_json::json!(level),
                );
                let text = form.clean("content_warning_text");
                settings.insert("content_warning_text".to_string(), serde_json::json!(text));
            }
            action_result(
                client
                    .update_guild_settings(guild_id, &serde_json::Value::Object(settings))
                    .await,
                "Guild settings updated",
                "Failed to update guild settings",
            )
        }
        "update_disabled_operations" => {
            let Ok(operations) =
                form.parse_list_values::<i64>(&["disabled_operations[]", "disabled_operations"])
            else {
                return FlashData::error("Invalid disabled operation value");
            };
            let disabled_operations = operations.into_iter().fold(0_i64, |acc, value| acc | value);
            let settings = serde_json::json!({
                "disabled_operations": disabled_operations,
            });
            action_result(
                client.update_guild_settings(guild_id, &settings).await,
                "Guild disabled operations updated",
                "Failed to update disabled operations",
            )
        }
        "force_add_user" => {
            let Some(user_id) = get("user_id") else {
                return FlashData::error("User ID is required");
            };
            action_result(
                client.force_add_user_to_guild(&user_id, guild_id).await,
                "User added to guild",
                "Failed to add user to guild",
            )
        }
        "ban_member" => {
            let Some(user_id) = get("user_id") else {
                return FlashData::error("User ID is required");
            };
            action_result(
                client.ban_guild_member(guild_id, &user_id).await,
                "Guild member banned",
                "Failed to ban guild member",
            )
        }
        "kick_member" => {
            let Some(user_id) = get("user_id") else {
                return FlashData::error("User ID is required");
            };
            action_result(
                client.kick_guild_member(guild_id, &user_id).await,
                "Guild member kicked",
                "Failed to kick guild member",
            )
        }
        "refresh_search_index" => {
            let index_type = get("index_type").unwrap_or_default();
            action_result(
                client
                    .refresh_search_index(&index_type, Some(guild_id))
                    .await,
                "Search index refresh started",
                "Failed to refresh search index",
            )
        }
        "delete_emoji" => {
            let Some(emoji_id) = get("emoji_id") else {
                return FlashData::error("Emoji ID is required");
            };
            action_result(
                client.purge_assets(guild_id, &[emoji_id]).await,
                "Emoji deleted",
                "Failed to delete emoji",
            )
        }
        "delete_sticker" => {
            let Some(sticker_id) = get("sticker_id") else {
                return FlashData::error("Sticker ID is required");
            };
            action_result(
                client.purge_assets(guild_id, &[sticker_id]).await,
                "Sticker deleted",
                "Failed to delete sticker",
            )
        }
        "delete_thread" => {
            let Some(thread_id) = get("thread_id") else {
                return FlashData::error("Thread ID is required");
            };
            action_result(
                client.delete_thread_channel(&thread_id).await,
                "Thread deleted",
                "Failed to delete thread",
            )
        }
        "trigger_archive" => {
            let inc = form.bool_value("include_attachments");
            action_result(
                client.trigger_guild_archive(guild_id, inc).await,
                "Guild archive triggered",
                "Failed to trigger guild archive",
            )
        }
        _ => FlashData::error("Unknown guild action"),
    }
}

async fn remove_community(
    client: &AdminApiClient,
    guild_id: &str,
    form: &MultiValueForm,
) -> FlashData {
    let basis = match basis_from_form(form) {
        Ok(basis) => basis,
        Err(message) => return FlashData::error(message),
    };
    let community_basis = match &basis {
        BasisSubmission::Enforcement(submission) => {
            CommunityRemovalBasis::Enforcement(submission.decision.clone())
        }
        BasisSubmission::HolderRequest(_) => CommunityRemovalBasis::HolderRequest,
        BasisSubmission::Housekeeping(_) => return FlashData::error("Choose a basis"),
    };
    match client
        .delete_guild(guild_id, community_basis, basis.internal_note())
        .await
    {
        Ok(_) => FlashData::success("Community removed"),
        Err(error) => {
            tracing::warn!(%error, guild_id, "admin API request failed: remove community");
            FlashData::error(error.detail_message().map_or_else(
                || "Failed to remove the community".to_owned(),
                |message| format!("Failed to remove the community: {message}"),
            ))
        }
    }
}

fn action_result<T, E: std::fmt::Display>(
    result: Result<T, E>,
    success_message: &'static str,
    error_message: &'static str,
) -> FlashData {
    match result {
        Ok(_) => FlashData::success(success_message),
        Err(error) => {
            tracing::warn!(%error, "admin API request failed: guild action");
            FlashData::error(error_message)
        }
    }
}

fn parse_planned_join_waves_until(form: &MultiValueForm) -> Result<Option<String>, &'static str> {
    let Some(value) = form.clean("planned_join_waves_until") else {
        return Ok(None);
    };
    let with_seconds = if value.len() == 16 {
        format!("{value}:00")
    } else {
        value
    };
    let format = time::format_description::parse_borrowed::<2>(
        "[year]-[month]-[day]T[hour]:[minute]:[second]",
    )
    .map_err(|_| "Failed to read the end date")?;
    time::PrimitiveDateTime::parse(&with_seconds, &format)
        .map_err(|_| "Enter the end date as a date and time")?
        .assume_utc()
        .format(&time::format_description::well_known::Rfc3339)
        .map(Some)
        .map_err(|_| "Failed to format the end date")
}

fn unique_strings(values: Vec<String>) -> Vec<String> {
    let mut seen = BTreeSet::new();
    values
        .into_iter()
        .filter(|value| seen.insert(value.clone()))
        .collect()
}

async fn guild_tab(
    State(state): State<AppState>,
    auth: axum::Extension<AuthContext>,
    Path((guild_id, tab)): Path<(String, String)>,
    Query(query): Query<GuildDetailQuery>,
    request: Request,
) -> Response {
    let config = state.config();
    if let Some(redirect) = htmx::tab_page_redirect(
        request.headers(),
        request.uri().query(),
        &format!("{}/guilds", config.base_path),
        &guild_id,
        &tab,
    ) {
        return redirect;
    }
    let csrf_token = csrf::get_csrf_token(&request);
    let client = AdminApiClient::new(state.http_client(), config, &auth.0.session);
    let admin_acls = auth.0.acls();

    let tq = to_tab_query(&query);
    if let Some(markup) = guild_tabs::render(
        &client,
        config,
        &csrf_token,
        &guild_id,
        normalize_guild_tab(&tab),
        &tq,
        admin_acls,
    )
    .await
    {
        return Html(markup.into_string()).into_response();
    }

    let guild = client
        .lookup_guild(&guild_id)
        .await
        .log_error("load guild tab fallback")
        .flatten();
    let markup = match guild {
        Some(ref g) => templates::pages::guild_detail::simple_tab_content(
            config,
            g,
            normalize_guild_tab(&tab),
            &csrf_token,
            admin_acls,
            state.account_identity(&client).await.is_username(),
        ),
        None => maud::html! {
            div class="p-4 text-red-600 text-sm" {
                "Failed to load guild data."
            }
        },
    };
    Html(markup.into_string()).into_response()
}

fn fluxer_voice_bot_refusal(readiness: Option<&GuildFluxerVoiceReadiness>) -> Option<FlashData> {
    fluxer_voice_bot_notice(readiness).map(|notice| {
        let message = format!("{notice} Tick the bot confirmation to grant {FLUXER_VOICE}.");
        FlashData::error(message.clone()).with_field_error(FLUXER_VOICE_CONFIRM_BOTS_FIELD, message)
    })
}

fn needs_fluxer_voice_bot_check(add_features: &[String], form: &MultiValueForm) -> bool {
    add_features.iter().any(|feature| feature == FLUXER_VOICE)
        && !form.bool_value(FLUXER_VOICE_CONFIRM_BOTS_FIELD)
}

fn to_tab_query(q: &GuildDetailQuery) -> guild_tabs::GuildTabQuery {
    guild_tabs::GuildTabQuery {
        members_page: q.page,
        reports_page: q.reports_page,
        audit_before: q.before.clone(),
        badge_query: q.badge_q.clone(),
        badge_picks: crate::api::badges::parse_badge_picks(q.badge_pick.as_deref()),
    }
}

fn normalize_guild_tab(tab: &str) -> &str {
    match tab {
        "audit-log" => "audit_log",
        "audit-logs" => "audit_logs",
        other => other,
    }
}
