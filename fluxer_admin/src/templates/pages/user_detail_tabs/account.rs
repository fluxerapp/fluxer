// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::{
    acl,
    api::{
        generated::types::{
            AdminUserCustomStatusResponse, AdminUserDataPackageListResponse, EnforcementKindType,
            HarvestStatus, HarvestStatusResponseSchema,
        },
        types::{
            AccountIdentityMode, AdminEmailBounce, AdminUser, PasswordResetLinkResponse,
            UserSession, WebAuthnCredential,
        },
    },
    config::AdminConfig,
    templates::components::{
        alert::{AlertVariant, alert},
        custom_status::{CUSTOM_STATUS_ID, CustomStatusForm, custom_status_body},
        enforcement_fields::{
            BasisFields, DecisionFields, FIELD_HELP_CLASS, basis_fields, internal_note_field,
        },
        form::{Checkbox, csrf_input, form_actions, submit_button},
        page_container::{card_with_header, detail_row},
    },
    utils::{
        file_size::format_file_size,
        timestamps::{admin_timestamp_unix, format_admin_timestamp},
    },
};
use maud::{Markup, html};

const INPUT_CLS: &str = "block w-full rounded-md border border-neutral-300 px-3 py-2 \
                          text-sm shadow-sm focus:border-brand-primary focus:outline-none \
                          focus:ring-1 focus:ring-brand-primary";
const RECENT_BOUNCE_SECONDS: i64 = 30 * 86_400;
const BTN_CLS: &str = "w-full inline-flex items-center justify-center rounded-md \
                        bg-brand-primary px-4 py-2 text-sm font-medium text-white \
                        shadow-sm hover:bg-brand-primary-dark";

pub struct AccountTabOptions<'a> {
    pub admin_acls: &'a [String],
    pub account_identity: AccountIdentityMode,
    pub username_from_sso: bool,
    pub reset_link_available: bool,
    pub password_reset_link: Option<&'a PasswordResetLinkResponse>,
}

pub struct AccountTabData<'a> {
    pub user: &'a AdminUser,
    pub sessions: &'a [UserSession],
    pub webauthn_credentials: &'a [WebAuthnCredential],
    pub custom_status: Option<&'a AdminUserCustomStatusResponse>,
    pub data_packages: Option<&'a AdminUserDataPackageListResponse>,
}

pub fn account_tab(
    config: &AdminConfig,
    data: &AccountTabData<'_>,
    csrf_token: &str,
    options: &AccountTabOptions<'_>,
) -> Markup {
    let base = &config.base_path;
    let user = data.user;
    let identity = options.account_identity;
    let can_create_reset_link = options.reset_link_available
        && acl::has_permission(options.admin_acls, acl::USER_CREATE_PASSWORD_RESET_LINK);
    let data_package_email = user
        .email
        .as_deref()
        .filter(|_| !options.reset_link_available && !user.bot)
        .filter(|_| acl::has_permission(options.admin_acls, acl::USER_UPDATE_EMAIL));
    let can_revoke_recovery_kit = identity.is_username()
        && !user.bot
        && acl::has_permission(options.admin_acls, acl::USER_DELETE_RECOVERY_KIT);
    let email_bounce = user.email_bounce.as_ref().filter(|bounce| {
        !identity.is_username() && (user.email_bounced || bounced_recently(bounce))
    });
    html! {
        div class="space-y-6" {
            @if let Some(bounce) = email_bounce {
                (email_bounce_card(base, user, bounce, csrf_token, options.admin_acls))
            }
            @if can_create_reset_link {
                (password_reset_link_card(base, user, csrf_token, options.password_reset_link))
            }
            (edit_account_card(base, user, csrf_token, identity, options.username_from_sso))
            (sessions_card(config, data.sessions))
            (quick_actions_card(base, user, csrf_token, &QuickActions {
                identity,
                send_reset_email: !options.reset_link_available,
                can_revoke_recovery_kit,
            }))
            @if let Some(email) = data_package_email {
                (data_package_card(base, user, email, data.data_packages, csrf_token))
            }
            (clear_fields_card(base, user, csrf_token))
            @if acl::has_permission(options.admin_acls, acl::USER_LOOKUP) {
                (custom_status_card(base, user, data.custom_status, csrf_token, options.admin_acls))
            }
            (user_status_card(base, user, csrf_token))
            (security_actions_card(base, user, csrf_token))
            (webauthn_credentials_card(base, user, data.webauthn_credentials, csrf_token))
        }
    }
}

fn bounced_recently(bounce: &AdminEmailBounce) -> bool {
    let now = time::OffsetDateTime::now_utc().unix_timestamp();
    bounce
        .bounced_at
        .as_deref()
        .and_then(admin_timestamp_unix)
        .is_some_and(|bounced_at| now - bounced_at < RECENT_BOUNCE_SECONDS)
}

fn bounce_provider_label(provider: &str) -> &str {
    match provider {
        "sweego" => "Sweego",
        "sendgrid" => "SendGrid",
        other => other,
    }
}

fn bounce_reason_text(bounce: &AdminEmailBounce, email: Option<&str>) -> String {
    let domain = email
        .and_then(|email| email.rsplit_once('@'))
        .map(|(_, domain)| domain);
    let server = domain.unwrap_or("The mail server");
    let provider = bounce
        .provider
        .as_deref()
        .map_or("The mail provider", bounce_provider_label);
    match bounce.reason.as_deref() {
        Some("no_such_user") => format!("{server} said the address does not exist"),
        Some("disabled_account") => format!("{server} said the account is disabled or inactive"),
        Some("bad_domain") => format!(
            "{} has no working mail server",
            domain.unwrap_or("The domain")
        ),
        Some("suppressed") => {
            format!("{provider} refused to send because the address bounced before")
        }
        Some(other) => other.to_owned(),
        None => "Not recorded".to_owned(),
    }
}

fn email_bounce_card(
    base: &str,
    user: &AdminUser,
    bounce: &AdminEmailBounce,
    csrf_token: &str,
    admin_acls: &[String],
) -> Markup {
    let tracks_deliveries = bounce.provider.as_deref() == Some("sweego");
    html! {
        (card_with_header("Email bounce", html! {
            div class="space-y-4" {
                dl class="divide-y divide-neutral-100" {
                    (detail_row("Status", html! {
                        @if user.email_bounced {
                            span class="text-orange-600" { "Bounced" }
                            ". Fluxer sends no email to this address until the bounce is cleared."
                        } @else {
                            "Cleared. Fluxer sends email to this address again."
                        }
                    }))
                    (detail_row("Bounced", html! {
                        @if let Some(at) = bounce.bounced_at.as_deref() {
                            (format_admin_timestamp(at))
                        } @else {
                            span class="text-neutral-400" { "Not recorded" }
                        }
                    }))
                    (detail_row("Provider", html! {
                        @if let Some(provider) = bounce.provider.as_deref() {
                            (bounce_provider_label(provider))
                        } @else {
                            span class="text-neutral-400" { "Not recorded" }
                        }
                    }))
                    (detail_row("Reason", html! {
                        (bounce_reason_text(bounce, user.email.as_deref()))
                    }))
                    (detail_row("Rejection text", html! {
                        @if let Some(details) = bounce.details.as_deref() {
                            span class="break-words font-mono text-xs" { (details) }
                        } @else {
                            span class="text-neutral-400" { "Not recorded" }
                        }
                    }))
                    (detail_row("Delivered after the bounce", html! {
                        @if let Some(at) = bounce.delivered_after_bounce_at.as_deref() {
                            "Yes, on " (format_admin_timestamp(at)) ". This cleared the bounce."
                        } @else if tracks_deliveries {
                            "No delivery recorded since the bounce"
                        } @else {
                            span class="text-neutral-400" { "Not tracked for this provider" }
                        }
                    }))
                }
                @if acl::has_permission(admin_acls, acl::USER_UPDATE_EMAIL_BOUNCE) {
                    form method="post"
                        action={(base) "/users/" (user.id) "?action=clear_email_bounce&tab=account"}
                        data-admin-refresh-on-success="#user-tab-content" {
                        (csrf_input(csrf_token))
                        div class="space-y-3" {
                            p class="text-sm text-neutral-600" {
                                "Clear bounce removes the bounce so Fluxer sends email to this address again. \
                                 The address stays unverified, so the user can ask for a new verification email."
                            }
                            (internal_note_field("clear-bounce", "Staff only. Saved in the audit log."))
                            (form_actions(submit_button("Clear bounce")))
                        }
                    }
                } @else {
                    p class="text-sm text-neutral-500" {
                        "Clearing the bounce needs the " (acl::USER_UPDATE_EMAIL_BOUNCE) " permission."
                    }
                }
            }
        }))
    }
}

fn password_reset_link_card(
    base: &str,
    user: &AdminUser,
    csrf_token: &str,
    link: Option<&PasswordResetLinkResponse>,
) -> Markup {
    let action_url = format!(
        "{base}/users/{}?action=create_password_reset_link&tab=account",
        user.id
    );
    html! {
        (card_with_header("Password Reset Link", html! {
            div class="space-y-4" {
                (password_reset_link_result(link))
                p class="text-sm text-neutral-600" {
                    "Create a one-time link that lets this user choose a new password. \
                     Hand it to them yourself. It works once and expires after an hour."
                }
                form method="post"
                    action=(&action_url)
                    data-admin-result-form="true"
                    hx-post=(&action_url)
                    hx-target={"#" (PASSWORD_RESET_LINK_RESULT_ID)}
                    hx-swap="outerHTML"
                    hx-push-url="false" {
                    (csrf_input(csrf_token))
                    button type="submit" class=(BTN_CLS) { "Create Password Reset Link" }
                }
            }
        }))
    }
}

pub const PASSWORD_RESET_LINK_RESULT_ID: &str = "password-reset-link-result";

pub fn password_reset_link_result(link: Option<&PasswordResetLinkResponse>) -> Markup {
    html! {
        div id=(PASSWORD_RESET_LINK_RESULT_ID) hx-history=[link.is_some().then_some("false")] {
            @if let Some(link) = link {
                (alert(AlertVariant::Success, Some("Password reset link created"), html! {
                    div class="flex flex-col gap-2" {
                        p class="text-sm" {
                            "Copy this link now. It is shown only once."
                        }
                        div class="flex items-center gap-2" {
                            input type="url" readonly value=(link.url)
                                aria-label="Password reset link"
                                class="h-8 min-w-0 flex-1 rounded-lg border border-green-200 bg-white px-3 py-1.5 text-xs text-neutral-900";
                            button type="button"
                                class="inline-flex h-8 shrink-0 items-center justify-center rounded-lg border border-neutral-300 bg-neutral-50 px-3 text-xs font-medium text-neutral-700 hover:border-neutral-400 hover:text-neutral-900"
                                data-copy-value=(link.url)
                                onclick="window.__adminCopyToClipboard && window.__adminCopyToClipboard(this.dataset.copyValue, this, 'Copied')" {
                                "Copy Link"
                            }
                        }
                        p class="text-xs" {
                            "Expires " (format_admin_timestamp(&link.expires_at))
                        }
                    }
                }))
            }
        }
    }
}

fn edit_account_card(
    base: &str,
    user: &AdminUser,
    csrf_token: &str,
    identity: AccountIdentityMode,
    username_from_sso: bool,
) -> Markup {
    html! {
        (card_with_header("Edit Account Information", html! {
            div class="grid gap-4 md:grid-cols-2" {
                (post_form(base, &user.id, "change_username", "account", html! {
                    p class="text-sm font-medium text-neutral-700" { "Change Username:" }
                    input type="text" name="username" placeholder="New username"
                        required class=(INPUT_CLS);
                    @if !crate::utils::user_tag::unique_usernames() || user.bot {
                        input type="text" name="discriminator"
                            placeholder="Discriminator (optional)" inputmode="numeric" pattern="[0-9]{1,4}" maxlength="4"
                            class=(INPUT_CLS);
                    }
                    (form_actions(html! {
                        (submit_button("Change Username"))
                    }))
                    @if username_from_sso && !user.bot {
                        p class="text-sm text-neutral-500" {
                            "Usernames come from your SSO provider. The person's next SSO sign-in replaces this change."
                        }
                    }
                }, csrf_token))
                @if !identity.is_username() {
                    (post_form(base, &user.id, "change_email", "account", html! {
                        p class="text-sm font-medium text-neutral-700" { "Change Email:" }
                        input type="email" name="email" placeholder="New email address"
                            required class=(INPUT_CLS);
                        (form_actions(html! {
                            (submit_button("Change Email"))
                        }))
                    }, csrf_token))
                }
                (post_form(base, &user.id, "change_dob", "account", html! {
                    p class="text-sm font-medium text-neutral-700" { "Change Date of Birth:" }
                    input type="date" name="date_of_birth"
                        value=(user.date_of_birth.as_deref().unwrap_or(""))
                        required class=(INPUT_CLS);
                    (form_actions(html! {
                        (submit_button("Change Date of Birth"))
                    }))
                }, csrf_token))
            }
        }))
    }
}

fn sessions_card(config: &AdminConfig, sessions: &[UserSession]) -> Markup {
    let base = &config.base_path;
    let active: Vec<_> = sessions.iter().filter(|s| s.deleted_at.is_none()).collect();
    let terminated: Vec<_> = sessions.iter().filter(|s| s.deleted_at.is_some()).collect();
    html! {
        (card_with_header("Sessions", html! {
            @if sessions.is_empty() {
                p class="text-sm text-neutral-500" { "No sessions" }
            } @else {
                div class="space-y-3" {
                    @if !active.is_empty() {
                        p class="text-xs font-medium uppercase tracking-wide text-neutral-500" { "Active" }
                    }
                    @for s in &active {
                        (session_entry(base, s))
                    }
                    @if !terminated.is_empty() {
                        p class="mt-4 text-xs font-medium uppercase tracking-wide text-neutral-400" { "Terminated" }
                    }
                    @for s in &terminated {
                        (session_entry(base, s))
                    }
                }
            }
        }))
    }
}

fn session_entry(base: &str, s: &UserSession) -> Markup {
    let is_tombstone = s.deleted_at.is_some();
    let border_cls = if is_tombstone {
        "rounded-lg border border-neutral-200 bg-neutral-100/60 p-4 opacity-75"
    } else {
        "rounded-lg border border-neutral-200 bg-neutral-50 p-4"
    };
    html! {
        div class=(border_cls) {
            div class="grid grid-cols-2 gap-x-6 gap-y-3 text-sm md:grid-cols-3" {
                (meta_cell("Session ID", html! {
                    span class="text-xs" { (s.session_id_hash) }
                    @if is_tombstone {
                        span class="ml-2 inline-flex items-center rounded-full bg-neutral-200 px-2 py-0.5 text-xs font-medium text-neutral-600" { "Terminated" }
                    }
                }))
                (meta_cell("Created", html! { (format_admin_timestamp(&s.created_at)) }))
                @if let Some(ref d) = s.deleted_at {
                    (meta_cell("Terminated", html! { (format_admin_timestamp(d)) }))
                } @else {
                    (meta_cell("Last Used", html! { (format_admin_timestamp(&s.approx_last_used_at)) }))
                }
                div class="md:col-span-3" {
                    (meta_cell("IP Address", html! {
                        @if let Some(ref ip) = s.client_ip {
                            span class="" { (ip) }
                            a href={(base) "/users?ip=" (ip)}
                                class="ml-2 text-xs text-blue-600 no-underline hover:underline" {
                                "Find related users"
                            }
                            @if let Some(ref rev) = s.client_ip_reverse {
                                span class="ml-2 text-neutral-600" { "(" (rev) ")" }
                            }
                        } @else {
                            span class="text-neutral-600" { "Cleared after the session went unused" }
                        }
                    }))
                }
                @if let Some(ref p) = s.client_platform {
                    (meta_cell("Platform", html! { (p) }))
                }
                @if let Some(ref o) = s.client_os {
                    (meta_cell("OS", html! { (o) }))
                }
                @if let Some(ref l) = s.client_location {
                    (meta_cell("Location", html! { (l) }))
                }
                @if let Some(app) = session_app_label(s) {
                    (meta_cell("App", html! { (app) }))
                }
            }
        }
    }
}

fn session_app_label(s: &UserSession) -> Option<String> {
    let mut parts = Vec::new();
    if let Some(ref version) = s.app_version {
        parts.push(version.clone());
    }
    if let Some(build) = s.app_build_number {
        parts.push(format!("build {build}"));
    }
    match (s.app_release_channel.as_deref(), s.app_beta_number) {
        (Some(channel), Some(beta)) => parts.push(format!("{channel} {beta}")),
        (Some(channel), None) => parts.push(channel.to_owned()),
        (None, _) => {}
    }
    (!parts.is_empty()).then(|| parts.join(", "))
}

struct QuickActions {
    identity: AccountIdentityMode,
    send_reset_email: bool,
    can_revoke_recovery_kit: bool,
}

fn quick_actions_card(
    base: &str,
    user: &AdminUser,
    csrf_token: &str,
    actions: &QuickActions,
) -> Markup {
    html! {
        (card_with_header("Quick Actions", html! {
            div class="flex flex-wrap gap-3" {
                @if !user.email_verified && !actions.identity.is_username() {
                    (action_form(base, &user.id, "verify_email", "account",
                        "Verify Email", csrf_token))
                }
                @if actions.send_reset_email {
                    (action_form(base, &user.id, "send_password_reset", "account",
                        "Send Password Reset", csrf_token))
                }
                @if actions.can_revoke_recovery_kit {
                    (action_form(base, &user.id, "revoke_recovery_kit", "account",
                        "Revoke Recovery Kit", csrf_token))
                }
            }
        }))
    }
}

fn data_package_card(
    base: &str,
    user: &AdminUser,
    email: &str,
    packages: Option<&AdminUserDataPackageListResponse>,
    csrf_token: &str,
) -> Markup {
    let building = packages.is_some_and(|list| {
        list.data_packages.iter().any(|package| {
            matches!(
                package.status,
                HarvestStatus::Pending | HarvestStatus::Processing
            )
        })
    });
    html! {
        (card_with_header("Send data package", html! {
            div class="space-y-4" {
                p class="text-sm text-neutral-600" {
                    "Builds the same export the user can request in the app and emails a download link to "
                    span class="font-medium text-neutral-900" { (email) }
                    ". The link expires after 7 days."
                }
                @if building {
                    p class="text-sm text-neutral-600" {
                        "A data package is still being built. You can send another one when it is done."
                    }
                } @else {
                    (action_form(base, &user.id, "send_data_package", "account",
                        "Send data package", csrf_token))
                }
                @if let Some(list) = packages.filter(|list| !list.data_packages.is_empty()) {
                    div class="space-y-2" {
                        p class="text-sm font-medium text-neutral-700" { "Recent data packages" }
                        ul class="divide-y divide-neutral-100 rounded-lg border border-neutral-200" {
                            @for package in &list.data_packages {
                                (data_package_row(package))
                            }
                        }
                    }
                }
            }
        }))
    }
}

fn data_package_row(package: &HarvestStatusResponseSchema) -> Markup {
    let status = match package.status {
        HarvestStatus::Pending => "Queued".to_owned(),
        HarvestStatus::Processing => format!("Building, {}%", package.progress_percent.round()),
        HarvestStatus::Completed => "Sent".to_owned(),
        HarvestStatus::Failed => "Failed".to_owned(),
    };
    let size = package
        .file_size
        .as_deref()
        .and_then(|size| size.parse::<u64>().ok())
        .map(format_file_size);
    html! {
        li class="flex flex-wrap items-baseline justify-between gap-2 px-3 py-2 text-sm"
            data-data-package=(package.harvest_id.as_str()) {
            span class="text-neutral-900" { "Requested " (format_admin_timestamp(&package.created_at)) }
            span class="text-neutral-600" {
                (status)
                @if let Some(size) = size {
                    ", " (size)
                }
                @if let Some(completed) = package.completed_at.as_deref() {
                    ", finished " (format_admin_timestamp(completed))
                }
                @if let Some(error) = package.error_message.as_deref().filter(|_| matches!(package.status, HarvestStatus::Failed)) {
                    ": " (error)
                }
            }
        }
    }
}

fn clear_fields_card(base: &str, user: &AdminUser, csrf_token: &str) -> Markup {
    let has = user.avatar.is_some()
        || user.banner.is_some()
        || user.bio.is_some()
        || user.pronouns.is_some()
        || user.global_name.is_some();
    if !has {
        return html! {};
    }
    let action_url = format!("{base}/users/{}?action=clear_fields&tab=account", user.id);
    html! {
        (card_with_header("Clear profile fields", html! {
            form method="post"
                action=(&action_url)
                hx-post=(&action_url)
                hx-target="#flash-container"
                hx-swap="none"
                hx-push-url="false" {
                (csrf_input(csrf_token))
                div class="space-y-4" {
                    div class="grid grid-cols-2 gap-3 md:grid-cols-3" {
                        @if user.avatar.is_some() { (Checkbox {
                            name: "fields[]",
                            value: "avatar",
                            label: "Avatar",
                            checked: false,
                            enabled: true,
                        }.render()) }
                        @if user.banner.is_some() { (Checkbox {
                            name: "fields[]",
                            value: "banner",
                            label: "Banner",
                            checked: false,
                            enabled: true,
                        }.render()) }
                        @if user.bio.is_some() { (Checkbox {
                            name: "fields[]",
                            value: "bio",
                            label: "Bio",
                            checked: false,
                            enabled: true,
                        }.render()) }
                        @if user.pronouns.is_some() { (Checkbox {
                            name: "fields[]",
                            value: "pronouns",
                            label: "Pronouns",
                            checked: false,
                            enabled: true,
                        }.render()) }
                        @if user.global_name.is_some() { (Checkbox {
                            name: "fields[]",
                            value: "global_name",
                            label: "Display name",
                            checked: false,
                            enabled: true,
                        }.render()) }
                    }
                    (basis_fields(&BasisFields {
                        decision: DecisionFields {
                            id_prefix: "clear-fields",
                            kind: EnforcementKindType::ProfileReset,
                            report_ids: &[],
                            messages: Some(&[]),
                            user_flags: Some(user.flags),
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
                                "The current values are saved as evidence before they are cleared. The cleared fields are the facts, so evidence and a note to the user are optional."
                            }
                        },
                    }))
                    (form_actions(html! {
                        (submit_button("Clear selected fields"))
                    }))
                }
            }
        }))
    }
}

fn custom_status_card(
    base: &str,
    user: &AdminUser,
    custom_status: Option<&AdminUserCustomStatusResponse>,
    csrf_token: &str,
    admin_acls: &[String],
) -> Markup {
    let action_url = format!(
        "{base}/users/{}?action=clear_custom_status&tab=account",
        user.id
    );
    html! {
        div id=(CUSTOM_STATUS_ID) {
            (card_with_header("Custom status", custom_status_body(custom_status, &CustomStatusForm {
                action_url: &action_url,
                csrf_token,
                report_ids: &[],
                user_flags: Some(user.flags),
                can_clear: acl::has_permission(admin_acls, acl::USER_UPDATE_PROFILE),
            })))
        }
    }
}

fn user_status_card(base: &str, user: &AdminUser, csrf_token: &str) -> Markup {
    html! {
        (card_with_header("User Status", html! {
            div class="grid grid-cols-1 gap-4 md:grid-cols-2" {
                (status_toggle(base, user, UserStatus::Bot, csrf_token))
                (status_toggle(base, user, UserStatus::System, csrf_token))
            }
        }))
    }
}

fn security_actions_card(base: &str, user: &AdminUser, csrf_token: &str) -> Markup {
    html! {
        (card_with_header("Security Actions", html! {
            div class="grid grid-cols-1 gap-3 md:grid-cols-2" {
                @if user.has_totp || !user.authenticator_types.is_empty() {
                    (action_form(base, &user.id, "disable_mfa", "account", "Disable two-factor", csrf_token))
                }
                (action_form(base, &user.id, "terminate_sessions", "account",
                    "Terminate All Sessions", csrf_token))
            }
        }))
    }
}

fn webauthn_credentials_card(
    base: &str,
    user: &AdminUser,
    credentials: &[WebAuthnCredential],
    csrf_token: &str,
) -> Markup {
    if credentials.is_empty() {
        return html! {};
    }
    html! {
        (card_with_header("WebAuthn Credentials", html! {
            div class="overflow-x-auto" {
                table class="w-full text-sm" {
                    thead {
                        tr class="border-neutral-200 border-b text-left" {
                            th class="pb-2 font-medium text-neutral-600" { "Name" }
                            th class="pb-2 font-medium text-neutral-600" { "Created" }
                            th class="pb-2 font-medium text-neutral-600" { "Last Used" }
                            th class="pb-2 font-medium text-neutral-600" {}
                        }
                    }
                    tbody {
                        @for credential in credentials {
                            (webauthn_credential_row(base, user, credential, csrf_token))
                        }
                    }
                }
            }
        }))
    }
}

fn webauthn_credential_row(
    base: &str,
    user: &AdminUser,
    credential: &WebAuthnCredential,
    csrf_token: &str,
) -> Markup {
    let action_url = format!(
        "{base}/users/{}?action=delete_webauthn_credential&tab=account",
        user.id
    );
    html! {
        tr class="border-neutral-100 border-b" {
            td class="py-2 pr-4" {
                p class="text-sm text-neutral-900" { (credential.name) }
            }
            td class="py-2 pr-4" {
                p class="text-sm text-neutral-900" { (format_admin_timestamp(&credential.created_at)) }
            }
            td class="py-2 pr-4" {
                p class="text-sm text-neutral-900" {
                    (credential.last_used_at.as_deref().map_or_else(|| "Never".to_string(), format_admin_timestamp))
                }
            }
            td class="py-2" {
                form method="post"
                    action=(&action_url)
                    hx-post=(&action_url)
                    hx-target="#flash-container"
                    hx-swap="none"
                    hx-push-url="false" {
                    (csrf_input(csrf_token))
                    input type="hidden" name="credential_id" value=(credential.id);
                    button type="submit"
                        class="inline-flex items-center justify-center rounded-md bg-brand-primary px-3 py-1.5 text-sm font-medium text-white shadow-sm hover:bg-brand-primary-dark" {
                        "Delete"
                    }
                }
            }
        }
    }
}

fn meta_cell(label: &str, value: Markup) -> Markup {
    html! { div { p class="text-sm font-medium text-neutral-500" { (label) } p class="text-sm text-neutral-900" { (value) } } }
}

fn post_form(base: &str, uid: &str, action: &str, tab: &str, body: Markup, csrf: &str) -> Markup {
    let action_url = format!("{base}/users/{uid}?action={action}&tab={tab}");
    html! {
        form method="post"
            action=(&action_url)
            hx-post=(&action_url)
            hx-target="#flash-container"
            hx-swap="none"
            hx-push-url="false"
            class="w-full" {
            (csrf_input(csrf))
            div class="space-y-2" { (body) }
        }
    }
}

fn action_form(base: &str, uid: &str, action: &str, tab: &str, label: &str, csrf: &str) -> Markup {
    let action_url = format!("{base}/users/{uid}?action={action}&tab={tab}");
    html! {
        form method="post"
            action=(&action_url)
            hx-post=(&action_url)
            hx-target="#flash-container"
            hx-swap="none"
            hx-push-url="false" {
            (csrf_input(csrf))
            button type="submit" class=(BTN_CLS) { (label) }
        }
    }
}

enum UserStatus {
    Bot,
    System,
}

fn status_toggle(base: &str, user: &AdminUser, status: UserStatus, csrf: &str) -> Markup {
    let (active, action, kind, title) = match status {
        UserStatus::Bot => (user.bot, "set_bot_status", "bot", "Bot"),
        UserStatus::System => (user.system, "set_system_status", "system", "System"),
    };
    let uid = &user.id;
    let status_val = if active { "false" } else { "true" };
    let label = format!("{} {} Status", if active { "Remove" } else { "Set" }, title);
    let action_url = format!("{base}/users/{uid}?action={action}&status={status_val}&tab=account");
    html! {
        form method="post"
            action=(&action_url)
            hx-post=(&action_url)
            hx-target="#flash-container"
            hx-swap="none"
            hx-push-url="false" {
            (csrf_input(csrf))
            input type="hidden" name=(kind) value=(status_val);
            button type="submit" class=(BTN_CLS) { (label) }
        }
    }
}
