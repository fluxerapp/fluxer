// SPDX-License-Identifier: AGPL-3.0-or-later

use reqwest::Method;

use crate::api::generated::types as generated_types;

use super::client::{AdminApiClient, ApiError, ApiResult};
use super::types::{BanCheckResult, BlocklistEntryPage, BulkBanResult};

impl AdminApiClient {
    pub async fn ban_email(&self, email: &str, audit_log_reason: Option<&str>) -> ApiResult<()> {
        self.create_blocklist_entry(
            "email",
            generated_types::AdminBlocklistEntryCreateRequest::from(
                generated_types::BanEmailRequest {
                    email: generated_types::EmailBlocklistEntryType::from(email.to_owned()),
                },
            ),
            audit_log_reason,
        )
        .await
    }

    pub async fn ban_ip(
        &self,
        ip: &str,
        duration_hours: u32,
        audit_log_reason: Option<&str>,
    ) -> ApiResult<()> {
        self.create_blocklist_entry(
            "ip",
            generated_types::AdminBlocklistEntryCreateRequest::from(
                generated_types::BanIpRequest {
                    duration_hours: Some(
                        i32::try_from(duration_hours)
                            .map_err(|e| ApiError::Parse(e.to_string()))?
                            .into(),
                    ),
                    ip: ip.to_owned(),
                },
            ),
            audit_log_reason,
        )
        .await
    }

    pub async fn ban_phrase(&self, phrase: &str, audit_log_reason: Option<&str>) -> ApiResult<()> {
        self.create_blocklist_entry(
            "phrase",
            generated_types::AdminBlocklistEntryCreateRequest::from(
                generated_types::BanPhraseRequest {
                    phrase: phrase.to_owned(),
                },
            ),
            audit_log_reason,
        )
        .await
    }

    pub async fn ban_url(&self, url: &str, audit_log_reason: Option<&str>) -> ApiResult<()> {
        self.create_blocklist_entry(
            "url",
            generated_types::AdminBlocklistEntryCreateRequest::from(
                generated_types::BanUrlRequest {
                    category: None,
                    notes: None,
                    severity: None,
                    source_url: None,
                    url: url.to_owned(),
                },
            ),
            audit_log_reason,
        )
        .await
    }

    pub async fn ban_url_domain(
        &self,
        domain: &str,
        match_subdomains: bool,
        audit_log_reason: Option<&str>,
    ) -> ApiResult<()> {
        self.create_blocklist_entry(
            "url-domain",
            generated_types::AdminBlocklistEntryCreateRequest::from(
                generated_types::BanUrlDomainRequest {
                    category: None,
                    domain: domain.to_owned(),
                    match_subdomains,
                    notes: None,
                    severity: None,
                    source_url: None,
                },
            ),
            audit_log_reason,
        )
        .await
    }

    pub async fn add_ip_block_exempt_email(
        &self,
        email: &str,
        duration_hours: u32,
        audit_log_reason: Option<&str>,
    ) -> ApiResult<()> {
        self.create_blocklist_entry(
            IP_BLOCK_EXEMPT_EMAIL_LIST,
            generated_types::AdminBlocklistEntryCreateRequest::from(
                generated_types::IpBlockExemptEmailRequest {
                    duration_hours: Some(
                        i32::try_from(duration_hours)
                            .map_err(|e| ApiError::Parse(e.to_string()))?
                            .into(),
                    ),
                    exempt_email: generated_types::EmailType::from(email.to_owned()),
                },
            ),
            audit_log_reason,
        )
        .await
    }

    pub async fn list_ip_block_exempt_emails(
        &self,
        after: Option<&str>,
    ) -> ApiResult<BlocklistEntryPage> {
        self.list_blocklist_entries(IP_BLOCK_EXEMPT_EMAIL_LIST, after)
            .await
    }

    pub async fn list_url_domain_entries(
        &self,
        after: Option<&str>,
    ) -> ApiResult<BlocklistEntryPage> {
        self.list_blocklist_entries("url-domain", after).await
    }

    async fn list_blocklist_entries(
        &self,
        list_type: &str,
        after: Option<&str>,
    ) -> ApiResult<BlocklistEntryPage> {
        let list_type = blocklist_list_type(list_type)?;
        let response = self
            .generated()
            .list_admin_blocklist_entries(list_type, after, Some(BLOCKLIST_PAGE_SIZE), None, None)
            .await
            .map_err(|e| self.generated_error(e))?;
        self.generated_value(response.into_inner())
    }

    pub async fn ban_file_sha(
        &self,
        sha256_hex: &str,
        audit_log_reason: Option<&str>,
    ) -> ApiResult<()> {
        self.create_blocklist_entry(
            "file-sha",
            generated_types::AdminBlocklistEntryCreateRequest::from(
                generated_types::BanFileShaRequest {
                    category: None,
                    content_type: None,
                    notes: None,
                    severity: None,
                    sha256_hex: sha256_hex.to_owned(),
                    source_url: None,
                },
            ),
            audit_log_reason,
        )
        .await
    }

    pub async fn bulk_ban_file_shas(
        &self,
        sha256_list: &[String],
        audit_log_reason: Option<&str>,
    ) -> ApiResult<BulkBanResult> {
        let body = generated_types::BulkBanFileShasRequest {
            sha256_list: sha256_list.to_vec(),
        };
        self.send(
            Method::PUT,
            "/admin/blocklists/file-sha/entries",
            Some(&body),
            audit_log_reason,
        )
        .await
    }

    pub async fn ban_avatar_hash(
        &self,
        hash_short: &str,
        audit_log_reason: Option<&str>,
    ) -> ApiResult<()> {
        self.create_blocklist_entry(
            "avatar-hash",
            generated_types::AdminBlocklistEntryCreateRequest::from(
                generated_types::BanAvatarHashRequest {
                    category: None,
                    hashes: vec![hash_short.to_owned()],
                    notes: None,
                    reason: None,
                    severity: None,
                    source_url: None,
                },
            ),
            audit_log_reason,
        )
        .await
    }

    pub async fn ban_profile_substring(
        &self,
        scope: &str,
        substring: &str,
        audit_log_reason: Option<&str>,
    ) -> ApiResult<()> {
        self.create_blocklist_entry(
            PROFILE_SUBSTRING_LIST,
            generated_types::AdminBlocklistEntryCreateRequest::from(profile_substring_request(
                scope, substring,
            )?),
            audit_log_reason,
        )
        .await
    }

    async fn create_blocklist_entry(
        &self,
        list_type: &str,
        body: generated_types::AdminBlocklistEntryCreateRequest,
        audit_log_reason: Option<&str>,
    ) -> ApiResult<()> {
        let list_type = blocklist_list_type(list_type)?;
        self.generated_with_reason(audit_log_reason)?
            .create_admin_blocklist_entry(list_type, &body)
            .await
            .map(drop)
            .map_err(|error| self.generated_error(error))
    }

    pub(crate) async fn delete_blocklist_entry(
        &self,
        list_type: &str,
        entry_value: &str,
        scope: Option<&str>,
        audit_log_reason: Option<&str>,
    ) -> ApiResult<()> {
        let list_type = blocklist_list_type(list_type)?;
        let scope = scope.map(blocklist_delete_scope).transpose()?;
        self.generated_with_reason(audit_log_reason)?
            .delete_admin_blocklist_entry(list_type, entry_value, scope)
            .await
            .map(drop)
            .map_err(|error| self.generated_error(error))
    }

    pub(crate) async fn check_blocklist_entry(
        &self,
        list_type: &str,
        entry_value: &str,
        scope: Option<&str>,
    ) -> ApiResult<BanCheckResult> {
        let list_type = blocklist_list_type(list_type)?;
        let scope = scope.map(blocklist_get_scope).transpose()?;
        let response = self
            .generated()
            .get_admin_blocklist_entry(list_type, entry_value, scope)
            .await
            .map_err(|e| self.generated_error(e))?;
        self.generated_value(response.into_inner())
    }
}

pub(crate) const PROFILE_SUBSTRING_LIST: &str = "profile-substring";

pub(crate) const IP_BLOCK_EXEMPT_EMAIL_LIST: &str = "ip-block-exempt-email";

const BLOCKLIST_PAGE_SIZE: &str = "200";

fn blocklist_list_type(list_type: &str) -> ApiResult<generated_types::AdminBlocklistListType> {
    generated_types::AdminBlocklistListType::try_from(list_type)
        .map_err(|e| ApiError::Parse(e.to_string()))
}

fn blocklist_get_scope(scope: &str) -> ApiResult<generated_types::GetAdminBlocklistEntryScope> {
    generated_types::GetAdminBlocklistEntryScope::try_from(scope)
        .map_err(|e| ApiError::Parse(e.to_string()))
}

fn blocklist_delete_scope(
    scope: &str,
) -> ApiResult<generated_types::DeleteAdminBlocklistEntryScope> {
    generated_types::DeleteAdminBlocklistEntryScope::try_from(scope)
        .map_err(|e| ApiError::Parse(e.to_string()))
}

fn profile_substring_request(
    scope: &str,
    substring: &str,
) -> ApiResult<generated_types::BanProfileSubstringRequest> {
    Ok(generated_types::BanProfileSubstringRequest {
        notes: None,
        reason: None,
        scope: generated_types::BanProfileSubstringRequestScope::try_from(scope)
            .map_err(|e| ApiError::Parse(e.to_string()))?,
        substrings: vec![substring.to_owned()],
    })
}
