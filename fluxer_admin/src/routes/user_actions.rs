// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::utils::plural::count_noun;
use crate::{
    admin_flags,
    api::{
        client::{AdminApiClient, ApiError},
        enforcement::ClosureRequest,
        generated::{
            snowflake,
            types::{
                AdminUserFeatureLimitRequestLimit, AdminUserMessageShredPreviewRequestEntriesItem,
                AdminUserMessageShredRequestEntriesItem, AdminUserMessageShredRequestPreviewToken,
            },
        },
        premium_refunds::{PremiumRefundResult, format_minor_amount},
    },
    middleware::flash::FlashData,
    templates::{
        components::enforcement_fields::{
            BasisSubmission, basis_from_form, decision_from_form, network_blocks_from_form,
            skipped_networks_summary,
        },
        pages::user_detail_tabs::moderation::LinkedReportMessage,
    },
    utils::{forms::MultiValueForm, snowflake::is_snowflake},
};
use std::collections::HashSet;

pub struct DispatchOutcome {
    pub flash: FlashData,
    pub redirect_params: Vec<(String, String)>,
}

impl DispatchOutcome {
    fn success(message: impl Into<String>) -> Self {
        Self {
            flash: FlashData::success(message),
            redirect_params: Vec::new(),
        }
    }

    fn info(message: impl Into<String>) -> Self {
        Self {
            flash: FlashData::info(message),
            redirect_params: Vec::new(),
        }
    }

    fn error(message: impl Into<String>) -> Self {
        Self {
            flash: FlashData::error(message),
            redirect_params: Vec::new(),
        }
    }

    fn from_result<T, E: std::fmt::Display>(
        result: Result<T, E>,
        success_message: impl Into<String>,
        error_message: impl Into<String>,
    ) -> Self {
        match result {
            Ok(_) => Self::success(success_message),
            Err(error) => {
                let error_message = error_message.into();
                tracing::warn!(%error, context = %error_message, "admin API request failed: user action");
                Self::error(error_message)
            }
        }
    }
}

pub async fn dispatch(
    client: &AdminApiClient,
    user_id: &str,
    action: &str,
    form: &MultiValueForm,
) -> DispatchOutcome {
    let get = |k: &str| form.clean(k);
    match action {
        "add_ip_block_exemption" | "remove_ip_block_exemption" => {
            let email = match client.get_user_by_id(user_id).await {
                Ok(user) => user.email,
                Err(error) => {
                    tracing::warn!(%error, user_id, "admin API request failed: load user for IP block exemption");
                    return DispatchOutcome::error("User not found");
                }
            };
            let Some(email) = email else {
                return DispatchOutcome::error("This account has no email address");
            };
            let verb = if action == "add_ip_block_exemption" {
                "add"
            } else {
                "remove"
            };
            let (level, message) = super::bans::execute_ip_block_exemption(
                client,
                verb,
                &email,
                get("duration_hours").as_deref(),
                get("audit_log_reason").as_deref(),
            )
            .await;
            if level == "success" {
                DispatchOutcome::success(message)
            } else {
                DispatchOutcome::error(message)
            }
        }
        "update_badges" => DispatchOutcome::from_result(
            client
                .update_user_badges(
                    user_id,
                    &form.list_values_any(&["badge_ids[]", "badge_ids"]),
                )
                .await,
            "User badges updated",
            "Failed to update user badges",
        ),
        "update_flags" => {
            let Ok(submitted) = form.parse_list_values::<u64>(&["flags[]", "flags"]) else {
                return DispatchOutcome::error("Invalid user flag value");
            };
            let selected = submitted.iter().copied().collect::<HashSet<_>>();
            let user = match client.get_user_by_id(user_id).await {
                Ok(user) => user,
                Err(error) => {
                    tracing::warn!(%error, user_id, "admin API request failed: load user for flag update");
                    return DispatchOutcome::error("User not found");
                }
            };
            let suspended = user.temp_banned_until.is_some();
            let editable =
                |flag: &u64| admin_flags::user_flag_is_editable(*flag, user.flags, suspended);
            let add = submitted
                .iter()
                .copied()
                .filter(|flag| user.flags & *flag == 0 && editable(flag))
                .map(|flag| flag.to_string())
                .collect::<Vec<_>>();
            let remove = admin_flags::USER_FLAGS
                .iter()
                .map(|flag| flag.value)
                .filter(|flag| {
                    user.flags & *flag != 0 && !selected.contains(flag) && editable(flag)
                })
                .map(|flag| flag.to_string())
                .collect::<Vec<_>>();
            DispatchOutcome::from_result(
                client.update_user_flags(user_id, &add, &remove).await,
                "User flags updated successfully",
                "Failed to update user flags",
            )
        }
        "update_premium_flags" => {
            let Ok(submitted) = form.parse_list_values::<i32>(&["flags[]", "flags"]) else {
                return DispatchOutcome::error("Invalid premium flag value");
            };
            let selected = submitted.iter().copied().collect::<HashSet<_>>();
            let user = match client.get_user_by_id(user_id).await {
                Ok(user) => user,
                Err(error) => {
                    tracing::warn!(%error, user_id, "admin API request failed: load user for premium flag update");
                    return DispatchOutcome::error("User not found");
                }
            };
            let current = user.premium_flags;
            let add = submitted
                .iter()
                .copied()
                .filter(|flag| {
                    current & *flag != *flag && admin_flags::premium_flag_is_editable(*flag)
                })
                .collect::<Vec<_>>();
            let remove = admin_flags::PREMIUM_FLAGS
                .iter()
                .map(|flag| flag.value)
                .filter(|flag| {
                    current & *flag == *flag
                        && !selected.contains(flag)
                        && admin_flags::premium_flag_is_editable(*flag)
                })
                .collect::<Vec<_>>();
            DispatchOutcome::from_result(
                client.update_premium_flags(user_id, &add, &remove).await,
                "Premium flags updated successfully",
                "Failed to update premium flags",
            )
        }
        "remove_premium" => {
            let Some(internal_note) = get("internal_note") else {
                return DispatchOutcome::error("Add an internal note");
            };
            match client.remove_premium(user_id, &internal_note).await {
                Ok(_) => DispatchOutcome::success("Premium removed"),
                Err(error) => decision_failure("Failed to remove premium", user_id, &error),
            }
        }
        "refund_latest_purchase" => {
            let Some(internal_note) = get("internal_note") else {
                return DispatchOutcome::error("Add an internal note");
            };
            match client
                .refund_latest_premium_purchase(user_id, &internal_note)
                .await
            {
                Ok(refund) => DispatchOutcome::success(refund_issued_message(&refund)),
                Err(error) => {
                    decision_failure("Failed to refund the latest purchase", user_id, &error)
                }
            }
        }
        "update_acls" => {
            let acls = form.list_values_any(&["acls[]", "acls"]);
            DispatchOutcome::from_result(
                client.set_user_acls(user_id, &acls).await,
                "User ACLs updated successfully",
                "Failed to update user ACLs",
            )
        }
        "update_traits" => {
            let traits = form.list_values_any(&["traits[]", "traits"]);
            DispatchOutcome::from_result(
                client.set_user_traits(user_id, &traits).await,
                "User traits updated successfully",
                "Failed to update user traits",
            )
        }
        "disable_mfa" => DispatchOutcome::from_result(
            client.disable_mfa(user_id).await,
            "Two-factor disabled successfully",
            "Failed to disable two-factor",
        ),
        "resend_verification_email" => DispatchOutcome::from_result(
            client.resend_verification_email(user_id).await,
            "Verification email sent successfully",
            "Failed to resend verification email",
        ),
        "verify_email" => DispatchOutcome::from_result(
            client.verify_email(user_id).await,
            "Email verified successfully",
            "Failed to verify email",
        ),
        "clear_email_bounce" => {
            let Some(internal_note) = get("internal_note") else {
                return DispatchOutcome::error("Add an internal note");
            };
            DispatchOutcome::from_result(
                client.clear_email_bounce(user_id, &internal_note).await,
                "Email bounce cleared",
                "Failed to clear the email bounce",
            )
        }
        "terminate_sessions" => DispatchOutcome::from_result(
            client.terminate_user_sessions(user_id).await,
            "User sessions terminated successfully",
            "Failed to terminate user sessions",
        ),
        "clear_fields" => {
            let fields = form.list_values_any(&["fields[]", "fields"]);
            if fields.is_empty() {
                return DispatchOutcome::error("Choose at least one field");
            }
            let basis = match basis_from_form(form) {
                Ok(basis) => basis,
                Err(message) => return DispatchOutcome::error(message),
            };
            match client.clear_user_fields(user_id, &fields, &basis).await {
                Ok(_) => DispatchOutcome::success("Profile fields cleared"),
                Err(error) => {
                    decision_failure("Failed to clear the profile fields", user_id, &error)
                }
            }
        }
        "clear_custom_status" => {
            let basis = match basis_from_form(form) {
                Ok(basis) => basis,
                Err(message) => return DispatchOutcome::error(message),
            };
            match client.clear_user_custom_status(user_id, &basis).await {
                Ok(result) if result.cleared => DispatchOutcome::success("Custom status cleared"),
                Ok(_) => DispatchOutcome::info(
                    "Nothing was cleared because the custom status was already cleared or has expired",
                ),
                Err(error) => {
                    decision_failure("Failed to clear the custom status", user_id, &error)
                }
            }
        }
        "clear_member_fields" => {
            let Some(guild_id) = get("guild_id").filter(|id| is_snowflake(id)) else {
                return DispatchOutcome::error("Community ID is missing");
            };
            let fields = form.list_values_any(&["fields[]", "fields"]);
            if fields.is_empty() {
                return DispatchOutcome::error("Choose at least one field");
            }
            let basis = match basis_from_form(form) {
                Ok(basis) => basis,
                Err(message) => return DispatchOutcome::error(message),
            };
            match client
                .clear_guild_member_fields(&guild_id, user_id, &fields, &basis)
                .await
            {
                Ok(()) => DispatchOutcome::success("Community profile fields cleared"),
                Err(error) => decision_failure(
                    "Failed to clear the community profile fields",
                    user_id,
                    &error,
                ),
            }
        }
        "set_bot_status" => {
            let val = form.bool_value("bot");
            DispatchOutcome::from_result(
                client.set_bot_status(user_id, val).await,
                "Bot status updated successfully",
                "Failed to update bot status",
            )
        }
        "set_system_status" => {
            let val = form.bool_value("system");
            DispatchOutcome::from_result(
                client.set_system_status(user_id, val).await,
                "System status updated successfully",
                "Failed to update system status",
            )
        }
        "change_username" => {
            let Some(username) = get("username") else {
                return DispatchOutcome::error("Username is required");
            };
            let discriminator = get("discriminator");
            DispatchOutcome::from_result(
                client
                    .change_username(user_id, &username, discriminator.as_deref())
                    .await,
                "Username changed successfully",
                "Failed to change username",
            )
        }
        "change_email" => {
            let Some(email) = get("email") else {
                return DispatchOutcome::error("Email is required");
            };
            DispatchOutcome::from_result(
                client.change_email(user_id, &email).await,
                "Email changed successfully",
                "Failed to change email",
            )
        }
        "suspend" => {
            let Ok(Some(duration_hours)) = form.parse_value::<u32>("duration_hours") else {
                return DispatchOutcome::error("Choose a duration");
            };
            let submission = match decision_from_form(form) {
                Ok(submission) => submission,
                Err(message) => return DispatchOutcome::error(message),
            };
            let block_networks = match network_blocks_from_form(form) {
                Ok(block_networks) => block_networks,
                Err(message) => return DispatchOutcome::error(message),
            };
            let remove_evidence = form.bool_value("remove_evidence");
            match client
                .suspend_user(
                    user_id,
                    duration_hours,
                    remove_evidence,
                    block_networks,
                    &submission,
                )
                .await
            {
                Ok(response) => {
                    let done = if duration_hours == 0 {
                        "Account banned."
                    } else {
                        "Account suspended."
                    };
                    DispatchOutcome::success(with_skipped(done, &response.skipped_ips))
                }
                Err(error) => decision_failure("Failed to suspend the account", user_id, &error),
            }
        }
        "warn" => {
            let submission = match decision_from_form(form) {
                Ok(submission) => submission,
                Err(message) => return DispatchOutcome::error(message),
            };
            match client.warn_user(user_id, &submission).await {
                Ok(response) => DispatchOutcome::success(format!(
                    "Warning sent as decision {}",
                    response.decision_id.as_str()
                )),
                Err(error) => decision_failure("Failed to send the warning", user_id, &error),
            }
        }
        "unban" => {
            let Some(internal_note) = get("internal_note") else {
                return DispatchOutcome::error("Add an internal note");
            };
            match client.unban_user(user_id, Some(&internal_note)).await {
                Ok(_) => DispatchOutcome::success("Suspension lifted"),
                Err(error) => decision_failure("Failed to lift the suspension", user_id, &error),
            }
        }
        "ban_ip" => {
            let Some(ip) = get("ip") else {
                return DispatchOutcome::error("IP address is required");
            };
            let Ok(duration) = form.parse_value::<u32>("duration_hours") else {
                return DispatchOutcome::error("Invalid ban duration");
            };
            DispatchOutcome::from_result(
                client.ban_ip(&ip, duration.unwrap_or(0), None).await,
                "IP banned successfully",
                "Failed to ban IP",
            )
        }
        "ban_avatar" => {
            let Some(hash) = get("avatar_hash") else {
                return DispatchOutcome::error("Avatar hash is required");
            };
            DispatchOutcome::from_result(
                client.ban_avatar_hash(&hash, None).await,
                "Avatar hash banned successfully",
                "Failed to ban avatar hash",
            )
        }
        "close" => close_account(client, user_id, form).await,
        "limit_features" => {
            let Some(limit) = form
                .first("limit")
                .and_then(|value| AdminUserFeatureLimitRequestLimit::try_from(value).ok())
            else {
                return DispatchOutcome::error("Choose a limit");
            };
            let ends_at = match (limit, form.first("ends_on")) {
                (AdminUserFeatureLimitRequestLimit::Reports, Some(value)) => match parse_day(value)
                {
                    Some(ends_at) => Some(ends_at),
                    None => return DispatchOutcome::error("Enter the end date as a date"),
                },
                _ => None,
            };
            let submission = match decision_from_form(form) {
                Ok(submission) => submission,
                Err(message) => return DispatchOutcome::error(message),
            };
            match client
                .limit_features(user_id, limit, ends_at, &submission)
                .await
            {
                Ok(_) => DispatchOutcome::success("Feature limited"),
                Err(error) => decision_failure("Failed to limit the feature", user_id, &error),
            }
        }
        "cancel_deletion" => {
            let Some(expected) = get("expected_pending_deletion_at") else {
                return DispatchOutcome::error(
                    "The pending deletion is missing from the form. Reload and review.",
                );
            };
            if !form.bool_value("confirm") {
                return DispatchOutcome::error(
                    "Confirm whose deletion you are canceling before submitting",
                );
            }
            let Some(internal_note) = get("internal_note") else {
                return DispatchOutcome::error("Add an internal note");
            };
            match client
                .cancel_deletion(user_id, &expected, Some(&internal_note))
                .await
            {
                Ok(_) => DispatchOutcome::success("Deletion cancelled"),
                Err(error) => decision_failure("Failed to cancel the deletion", user_id, &error),
            }
        }
        "change_dob" => {
            let Some(dob) = get("date_of_birth") else {
                return DispatchOutcome::error("Date of birth is required");
            };
            DispatchOutcome::from_result(
                client.change_dob(user_id, &dob).await,
                "Date of birth changed successfully",
                "Failed to change date of birth",
            )
        }
        "trigger_archive" => {
            let inc = form.bool_value("include_attachments");
            DispatchOutcome::from_result(
                client.trigger_user_archive(user_id, inc).await,
                "User archive triggered successfully",
                "Failed to trigger user archive",
            )
        }
        "delete_webauthn_credential" => {
            let Some(cred_id) = get("credential_id") else {
                return DispatchOutcome::error("Credential ID is required");
            };
            DispatchOutcome::from_result(
                client.delete_webauthn_credential(user_id, &cred_id).await,
                "WebAuthn credential deleted successfully",
                "Failed to delete WebAuthn credential",
            )
        }
        "send_data_package" => match client.send_data_package(user_id).await {
            Ok(_) => DispatchOutcome::success(
                "Data package requested. The download link goes to the account's email address when the package is ready.",
            ),
            Err(ApiError::Http { status: 409, .. }) => DispatchOutcome::error(
                "A data package for this user is still being built. Send another one when it is done.",
            ),
            Err(error) => {
                tracing::warn!(%error, user_id, "admin API request failed: send data package");
                DispatchOutcome::error(error.refusal_message("Failed to send the data package"))
            }
        },
        "send_password_reset" => DispatchOutcome::from_result(
            client.send_password_reset(user_id).await,
            "Password reset sent successfully",
            "Failed to send password reset",
        ),
        "revoke_recovery_kit" => DispatchOutcome::from_result(
            client.revoke_recovery_kit(user_id).await,
            "Recovery kit revoked",
            "Failed to revoke recovery kit",
        ),
        "remove_relationship" => {
            let Some(target_id) = get("target_user_id").or_else(|| get("target_id")) else {
                return DispatchOutcome::error("Target user ID is required");
            };
            let category = get("category").unwrap_or_else(|| "friend".to_owned());
            if !is_relationship_category(&category) {
                return DispatchOutcome::error(format!(
                    "Invalid relationship category: {category}"
                ));
            }
            DispatchOutcome::from_result(
                client
                    .remove_relationship(user_id, &target_id, &category)
                    .await,
                "Relationship removed successfully",
                "Failed to remove relationship",
            )
        }
        "remove_relationships_by_category" => {
            let Some(category) = get("category") else {
                return DispatchOutcome::error("Relationship category is required");
            };
            if !is_relationship_category(&category) {
                return DispatchOutcome::error(format!(
                    "Invalid relationship category: {category}"
                ));
            }
            match client
                .remove_relationships_by_category(user_id, &category)
                .await
            {
                Ok(response) => DispatchOutcome::success(format!(
                    "Removed {} {} relationship(s)",
                    response.removed_count,
                    category.replace('_', " ")
                )),
                Err(error) => {
                    tracing::warn!(%error, user_id, category, "admin API request failed: remove relationships by category");
                    DispatchOutcome::error("Failed to remove relationships")
                }
            }
        }
        "delete_all_messages" => delete_all_messages(client, user_id, form).await,
        "cancel_bulk_message_deletion" => DispatchOutcome::from_result(
            client.cancel_bulk_message_deletion(user_id).await,
            "Bulk message deletion canceled successfully",
            "Failed to cancel bulk message deletion",
        ),
        "show_hidden_messages" => {
            let Some(internal_note) = get("internal_note") else {
                return DispatchOutcome::error("Add an internal note");
            };
            DispatchOutcome::from_result(
                client
                    .show_hidden_messages(user_id, Some(&internal_note))
                    .await,
                "Hidden messages are shown again",
                "Failed to show hidden messages",
            )
        }
        "message_shred" => message_shred(client, user_id, form).await,
        "remove_messages" => remove_messages(client, user_id, form).await,
        _ => DispatchOutcome::error(format!("Unknown user action: {action}")),
    }
}

fn with_skipped(
    done: &str,
    skipped: &[crate::api::generated::types::SkippedNetworkBlock],
) -> String {
    match skipped_networks_summary(skipped) {
        Some(summary) => format!("{done} {summary}"),
        None => done.to_owned(),
    }
}

async fn close_account(
    client: &AdminApiClient,
    user_id: &str,
    form: &MultiValueForm,
) -> DispatchOutcome {
    let Ok(Some(days_until_deletion)) = form.parse_value::<u32>("days_until_deletion") else {
        return DispatchOutcome::error("Enter the days until deletion");
    };
    let replace_pending_deletion_at = match form.clean("replace_pending_deletion_at") {
        Some(value) => match chrono::DateTime::parse_from_rfc3339(&value) {
            Ok(at) => Some(at.with_timezone(&chrono::Utc)),
            Err(_) => {
                return DispatchOutcome::error(
                    "The pending deletion is missing from the form. Reload and review.",
                );
            }
        },
        None => None,
    };
    let basis = match basis_from_form(form) {
        Ok(basis) => basis,
        Err(message) => return DispatchOutcome::error(message),
    };
    let enforcement = matches!(basis, BasisSubmission::Enforcement(_));
    let block_networks = match network_blocks_from_form(form) {
        Ok(block_networks) => block_networks.filter(|_| enforcement),
        Err(message) => return DispatchOutcome::error(message),
    };
    let immediate = form.bool_value("delete_immediately");
    if immediate && form.clean("delete_immediately_confirm").as_deref() != Some("DELETE") {
        return DispatchOutcome::error("Type DELETE to confirm deleting the account now");
    }
    let request = ClosureRequest {
        basis: basis.moderation_basis(),
        days_until_deletion,
        immediate,
        remove_evidence: enforcement && form.bool_value("remove_evidence"),
        block_networks,
        replace_pending_deletion_at,
        internal_note: basis.internal_note().map(str::to_owned),
    };
    match client.close_account(user_id, &request).await {
        Ok(response) => DispatchOutcome::success(with_skipped(
            if immediate {
                "Account closed. It is being deleted now."
            } else {
                "Account closed."
            },
            &response.skipped_ips,
        )),
        Err(error) => decision_failure("Failed to close the account", user_id, &error),
    }
}

async fn delete_all_messages(
    client: &AdminApiClient,
    user_id: &str,
    form: &MultiValueForm,
) -> DispatchOutcome {
    let basis = if parse_dry_run(form.first("dry_run")) {
        None
    } else {
        match basis_from_form(form) {
            Ok(basis) => Some(basis),
            Err(message) => return DispatchOutcome::error(message),
        }
    };
    let response = match client
        .delete_all_user_messages(user_id, basis.as_ref())
        .await
    {
        Ok(response) => response,
        Err(error) => return decision_failure("Failed to delete the messages", user_id, &error),
    };
    let message_count = u64::try_from(*response.message_count).unwrap_or_default();
    let channel_count = u64::try_from(*response.channel_count).unwrap_or_default();
    if basis.is_none() {
        return DispatchOutcome {
            flash: FlashData::success(format!(
                "Found {} in {}. Choose a basis to delete them.",
                count_noun(message_count, "message", "messages"),
                count_noun(channel_count, "channel", "channels")
            )),
            redirect_params: vec![
                ("delete_all_messages_dry_run".to_owned(), "true".to_owned()),
                (
                    "delete_all_messages_channel_count".to_owned(),
                    channel_count.to_string(),
                ),
                (
                    "delete_all_messages_message_count".to_owned(),
                    message_count.to_string(),
                ),
            ],
        };
    }
    match response.job_id {
        Some(job_id) => DispatchOutcome {
            flash: FlashData::success(removal_message(
                "Delete job queued",
                response.decision_id.as_ref().map(|id| id.as_str()),
            )),
            redirect_params: vec![("message_shred_job_id".to_owned(), job_id)],
        },
        None => DispatchOutcome::success("No messages to delete"),
    }
}

fn removal_message(queued: &str, decision_id: Option<&str>) -> String {
    match decision_id {
        Some(decision_id) => format!("{queued} as decision {decision_id}"),
        None => queued.to_owned(),
    }
}

fn parse_day(value: &str) -> Option<chrono::DateTime<chrono::Utc>> {
    chrono::NaiveDate::parse_from_str(value.trim(), "%Y-%m-%d")
        .ok()?
        .and_hms_opt(0, 0, 0)
        .map(|at| at.and_utc())
}

fn refund_issued_message(refund: &PremiumRefundResult) -> String {
    let amount = match (refund.refunded_amount_cents, refund.currency.as_deref()) {
        (Some(amount), Some(currency)) if amount > 0 => {
            format!(" for {}", format_minor_amount(amount, currency))
        }
        _ => String::new(),
    };
    match refund.status.as_str() {
        "succeeded" => format!("Refund issued{amount}"),
        "pending" | "requires_action" => {
            format!("Refund requested{amount}, waiting for the payment provider")
        }
        status => format!("Refund created with status {status}"),
    }
}

fn decision_failure(context: &str, user_id: &str, error: &ApiError) -> DispatchOutcome {
    tracing::warn!(%error, user_id, "admin API request failed: {context}");
    match error.detail_message() {
        Some(message) => DispatchOutcome::error(format!("{context}: {message}")),
        None => DispatchOutcome::error(context.to_owned()),
    }
}

fn is_relationship_category(category: &str) -> bool {
    matches!(
        category,
        "friend" | "incoming_request" | "outgoing_request" | "blocked"
    )
}

fn parse_dry_run(value: Option<&str>) -> bool {
    !matches!(value.map(|value| value.trim().to_ascii_lowercase()), Some(value) if value == "false" || value == "0")
}

async fn message_shred(
    client: &AdminApiClient,
    user_id: &str,
    form: &MultiValueForm,
) -> DispatchOutcome {
    let Some(preview_token) = form.clean("preview_token").and_then(|token| {
        token
            .parse::<AdminUserMessageShredRequestPreviewToken>()
            .ok()
    }) else {
        return DispatchOutcome::error("Preview the messages before you delete them.");
    };
    let basis = match basis_from_form(form) {
        Ok(basis) => basis,
        Err(message) => return DispatchOutcome::error(message),
    };
    let report_ids = match basis {
        BasisSubmission::Enforcement(_) => form.first("report_ids"),
        BasisSubmission::HolderRequest(_) | BasisSubmission::Housekeeping(_) => None,
    };
    let plan = match plan_message_shred(
        client,
        user_id,
        form.first("csv_data").unwrap_or_default(),
        report_ids,
    )
    .await
    {
        Ok(plan) => plan,
        Err(error) => return DispatchOutcome::error(error),
    };
    queue_planned_shred(client, user_id, plan, &basis, preview_token).await
}

async fn remove_messages(
    client: &AdminApiClient,
    user_id: &str,
    form: &MultiValueForm,
) -> DispatchOutcome {
    let mut basis = match basis_from_form(form) {
        Ok(basis) => basis,
        Err(message) => return DispatchOutcome::error(message),
    };
    let BasisSubmission::Enforcement(submission) = &mut basis else {
        return DispatchOutcome::error("Choose a basis");
    };
    let csv = submission
        .decision
        .evidence
        .drain(..)
        .map(|item| format!("{},{}\n", item.channel_id, item.message_id))
        .collect::<String>();
    let report_ids = form.values("report_ids").join("\n");
    let plan = match plan_message_shred(client, user_id, &csv, Some(&report_ids)).await {
        Ok(plan) => plan,
        Err(error) => return DispatchOutcome::error(error),
    };
    if plan.entries.is_empty() {
        return DispatchOutcome::error("Tick at least one message to remove");
    }
    let entries = plan
        .entries
        .iter()
        .map(
            |(channel_id, message_id)| AdminUserMessageShredPreviewRequestEntriesItem {
                channel_id: snowflake(channel_id),
                message_id: snowflake(message_id),
            },
        )
        .collect();
    let preview = match client.preview_message_shred(user_id, entries).await {
        Ok(preview) => preview,
        Err(error) => {
            return decision_failure("Failed to check the messages", user_id, &error);
        }
    };
    let expected = i64::try_from(plan.entries.len()).unwrap_or(i64::MAX);
    if !preview.skipped.is_empty() || i64::from(*preview.message_count) != expected {
        return DispatchOutcome::error(
            "Some of these messages are gone or were not sent by this user. Nothing was removed. Reload and review.",
        );
    }
    let Ok(preview_token) = preview
        .preview_token
        .parse::<AdminUserMessageShredRequestPreviewToken>()
    else {
        return DispatchOutcome::error("Failed to check the messages");
    };
    let mut outcome = queue_planned_shred(client, user_id, plan, &basis, preview_token).await;
    outcome.redirect_params.clear();
    outcome
}

async fn queue_planned_shred(
    client: &AdminApiClient,
    user_id: &str,
    plan: MessageShredPlan,
    basis: &BasisSubmission,
    preview_token: AdminUserMessageShredRequestPreviewToken,
) -> DispatchOutcome {
    let listed = plan.entries.len();
    let entries = plan
        .entries
        .iter()
        .map(
            |(channel_id, message_id)| AdminUserMessageShredRequestEntriesItem {
                channel_id: snowflake(channel_id),
                message_id: snowflake(message_id),
            },
        )
        .collect();
    let response = match client
        .queue_message_shred(user_id, entries, basis, preview_token)
        .await
    {
        Ok(response) => response,
        Err(error) => {
            return decision_failure("Failed to queue the message shred", user_id, &error);
        }
    };
    let queued = removal_message(
        &format!(
            "Deletion of {} queued",
            count_noun(listed as u64, "message", "messages")
        ),
        response.decision_id.as_ref().map(|id| id.as_str()),
    );
    let mut open = Vec::new();
    for report in &plan.linked {
        match client.get_report(&report.report_id).await {
            Ok(entry) if entry.status != 0 => {}
            _ => open.push(report.report_id.as_str()),
        }
    }
    let resolved = plan.linked.len() - open.len();
    let flash = match (plan.linked.len(), open.is_empty()) {
        (0, _) => FlashData::success(queued),
        (linked, true) => FlashData::success(format!(
            "{queued}. {} resolved.",
            reports_label(resolved, linked)
        )),
        (linked, false) => FlashData::error(format!(
            "{queued}. {} resolved. Still open: {}.",
            reports_label(resolved, linked),
            open.join(", ")
        )),
    };
    DispatchOutcome {
        flash,
        redirect_params: vec![("message_shred_job_id".to_owned(), response.job_id)],
    }
}

fn reports_label(resolved: usize, linked: usize) -> String {
    if resolved == linked {
        match linked {
            1 => "The linked report is".to_owned(),
            _ => format!("All {linked} linked reports are"),
        }
    } else {
        format!(
            "{resolved} of {} {}",
            count_noun(linked as u64, "linked report", "linked reports"),
            if resolved == 1 { "is" } else { "are" }
        )
    }
}

pub(super) struct MessageShredPlan {
    pub entries: Vec<(String, String)>,
    pub linked: Vec<LinkedReportMessage>,
}

pub(super) async fn plan_message_shred(
    client: &AdminApiClient,
    user_id: &str,
    csv: &str,
    report_ids: Option<&str>,
) -> Result<MessageShredPlan, String> {
    let mut entries = message_shred_entries(csv)?;
    let mut seen = HashSet::new();
    let mut linked = Vec::new();
    for report_id in report_ids
        .unwrap_or_default()
        .lines()
        .map(str::trim)
        .filter(|line| is_snowflake(line))
    {
        if !seen.insert(report_id) {
            continue;
        }
        let report = client.get_report(report_id).await.map_err(|error| {
            tracing::warn!(%error, report_id, "admin API request failed: get linked report");
            format!("Failed to load linked report {report_id}")
        })?;
        let message = match (
            report.reported_user_id.as_deref() == Some(user_id),
            report.reported_channel_id,
            report.reported_message_id,
        ) {
            (true, Some(channel_id), Some(message_id)) => Some((channel_id, message_id)),
            _ => None,
        };
        let added = match &message {
            Some(message) if !entries.contains(message) => {
                entries.push(message.clone());
                true
            }
            _ => false,
        };
        linked.push(LinkedReportMessage {
            report_id: report.report_id,
            message,
            added,
        });
    }
    Ok(MessageShredPlan { entries, linked })
}

fn message_shred_entries(csv: &str) -> Result<Vec<(String, String)>, String> {
    let entries = parse_message_shred_csv(csv)?;
    if entries.is_empty() {
        return Err("The CSV has no channel_id,message_id rows.".to_owned());
    }
    Ok(entries)
}

fn parse_message_shred_csv(csv: &str) -> Result<Vec<(String, String)>, String> {
    let mut entries = Vec::new();
    for line in csv.trim_start_matches('\u{feff}').lines() {
        let trimmed = line.trim();
        if trimmed.is_empty() {
            continue;
        }
        let parts: Vec<&str> = trimmed.split(',').map(unquote).collect();
        if parts.len() != 2 {
            return Err(
                "Each row must contain channel_id and message_id separated by a comma".to_owned(),
            );
        }
        if parts[0].eq_ignore_ascii_case("channel_id")
            && parts[1].eq_ignore_ascii_case("message_id")
        {
            continue;
        }
        entries.push((
            parse_csv_snowflake(parts[0], "channel_id", trimmed)?,
            parse_csv_snowflake(parts[1], "message_id", trimmed)?,
        ));
    }
    Ok(entries)
}

fn unquote(value: &str) -> &str {
    let value = value.trim();
    value
        .strip_prefix('"')
        .and_then(|inner| inner.strip_suffix('"'))
        .unwrap_or(value)
        .trim()
}

fn parse_csv_snowflake(value: &str, field: &str, row: &str) -> Result<String, String> {
    let trimmed = value.trim();
    if trimmed.is_empty() {
        return Err(format!("Invalid row format: {row}"));
    }
    if !trimmed.bytes().all(|byte| byte.is_ascii_digit()) {
        return Err(format!(
            "Invalid {field} on row: {row}. IDs must be whole numbers. A spreadsheet can round long IDs, so export them as text."
        ));
    }
    match trimmed.parse::<u64>() {
        Ok(parsed) => Ok(parsed.to_string()),
        Err(_) => Err(format!("Invalid {field} on row: {row}")),
    }
}
