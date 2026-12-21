// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::api::generated::{
    snowflake,
    types::{
        GetAdminUserSupportResourcesCountry, GetAdminUserSupportResourcesHelplineIds, Locale,
        SendSupportResourcesRequest, SendSupportResourcesResponse, SupportResourcesReasonSchema,
        SupportResourcesResponse, SupportTopicSchema,
    },
};

use super::client::{AdminApiClient, ApiError, ApiResult};

pub const UNKNOWN_COUNTRY: &str = "unknown";

#[derive(Clone, Debug, PartialEq)]
pub struct SupportOptions {
    pub topic: SupportTopicSchema,
    pub reason: SupportResourcesReasonSchema,
    pub country: Option<String>,
    pub language: Option<Locale>,
    pub helpline_ids: Option<Vec<String>>,
}

pub struct SupportSend<'a> {
    pub topic: SupportTopicSchema,
    pub reason: SupportResourcesReasonSchema,
    pub country: Option<&'a str>,
    pub language: Locale,
    pub helpline_ids: &'a [String],
    pub content: &'a str,
    pub message_id: Option<&'a str>,
    pub resolve_report_ids: &'a [String],
}

fn parse_error(error: impl std::fmt::Display) -> ApiError {
    ApiError::Parse(error.to_string())
}

pub fn helpline_ids_param(ids: Option<&[String]>) -> Option<String> {
    ids.map(|ids| ids.join(","))
}

impl AdminApiClient {
    pub async fn get_support_resources(
        &self,
        user_id: &str,
        options: &SupportOptions,
    ) -> ApiResult<SupportResourcesResponse> {
        let country = options
            .country
            .as_deref()
            .map(GetAdminUserSupportResourcesCountry::try_from)
            .transpose()
            .map_err(parse_error)?;
        let helpline_ids = helpline_ids_param(options.helpline_ids.as_deref())
            .map(GetAdminUserSupportResourcesHelplineIds::try_from)
            .transpose()
            .map_err(parse_error)?;
        let response = self
            .generated()
            .get_admin_user_support_resources(
                &snowflake(user_id),
                country.as_ref(),
                helpline_ids.as_ref(),
                options.language,
                Some(options.reason),
                Some(options.topic),
            )
            .await
            .map_err(|e| self.generated_error(e))?;
        Ok(response.into_inner())
    }

    pub async fn send_support_resources(
        &self,
        user_id: &str,
        send: &SupportSend<'_>,
    ) -> ApiResult<SendSupportResourcesResponse> {
        let body = SendSupportResourcesRequest {
            topic: send.topic,
            reason: send.reason,
            country: send
                .country
                .map(TryFrom::try_from)
                .transpose()
                .map_err(parse_error)?,
            language: send.language,
            helpline_ids: send
                .helpline_ids
                .iter()
                .map(|id| id.as_str().try_into())
                .collect::<Result<_, _>>()
                .map_err(parse_error)?,
            content: send.content.try_into().map_err(parse_error)?,
            message_id: send.message_id.map(snowflake),
            resolve_report_ids: send
                .resolve_report_ids
                .iter()
                .map(|id| snowflake(id))
                .collect(),
        };
        let response = self
            .generated()
            .send_admin_user_support_resources(&snowflake(user_id), &body)
            .await
            .map_err(|e| self.generated_error(e))?;
        Ok(response.into_inner())
    }
}
