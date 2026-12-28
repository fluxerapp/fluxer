// SPDX-License-Identifier: AGPL-3.0-or-later

pub mod apns;
pub mod fcm;
pub mod own_relay;
pub mod web_push;

use crate::metrics::{DeliveryRoute, Provider, SendResult, elapsed_ms};
use crate::relay;
use crate::server::AppState;
use crate::subscription::{Platform, Subscription};
use crate::vendor::VendorOutcome;
use fluxer_svc::metrics::now_ms;
use serde_json::Value;

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum SendOutcome {
    Accepted,
    TokenInvalid { reason: &'static str },
    Permanent { reason: String },
    Transient { reason: String },
    Deferred,
}

impl SendOutcome {
    pub fn deletes_token(&self) -> bool {
        matches!(self, Self::TokenInvalid { .. })
    }

    pub fn reason(&self) -> &str {
        match self {
            Self::Accepted => "accepted",
            Self::TokenInvalid { reason } => reason,
            Self::Permanent { reason } | Self::Transient { reason } => reason,
            Self::Deferred => "deferred",
        }
    }

    fn permanent(reason: impl Into<String>) -> Self {
        Self::Permanent {
            reason: reason.into(),
        }
    }

    fn transient(reason: impl Into<String>) -> Self {
        Self::Transient {
            reason: reason.into(),
        }
    }
}

impl From<VendorOutcome> for SendOutcome {
    fn from(outcome: VendorOutcome) -> Self {
        match outcome {
            VendorOutcome::Accepted => Self::Accepted,
            VendorOutcome::Unreachable(unreachable) if unreachable.is_permanent() => {
                Self::permanent(unreachable.label())
            }
            VendorOutcome::Unreachable(unreachable) => Self::transient(unreachable.label()),
            VendorOutcome::Refused(refusal) => match refusal.dead_token {
                Some(dead_token) => Self::TokenInvalid {
                    reason: dead_token.label(),
                },
                None if refusal.is_transient() => {
                    Self::transient(format!("http_{}_{}", refusal.status, refusal.reason))
                }
                None => Self::permanent(format!("http_{}_{}", refusal.status, refusal.reason)),
            },
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Route {
    WebPush,
    LegacyApns,
    LegacyFcm,
}

pub fn route_of(sub: &Subscription) -> Option<Route> {
    match sub.platform()? {
        Platform::WebPush | Platform::AndroidUnifiedPush => Some(Route::WebPush),
        Platform::IosApns if sub.is_web_push_registration() => Some(Route::WebPush),
        Platform::AndroidFcm if sub.is_web_push_registration() => Some(Route::WebPush),
        Platform::IosApnsVoip if sub.is_web_push_registration() => Some(Route::WebPush),
        Platform::IosApns => Some(Route::LegacyApns),
        Platform::AndroidFcm => Some(Route::LegacyFcm),
        Platform::IosApnsVoip => None,
    }
}

pub async fn send(state: &AppState, sub: &Subscription, envelope: &Value) -> SendOutcome {
    let (Some(platform), Some(route)) = (sub.platform(), route_of(sub)) else {
        return SendOutcome::permanent("unsupported_platform");
    };
    let started_ms = now_ms();
    let outcome = if relay_consent_missing(state, &sub.endpoint) {
        SendOutcome::permanent("relay_consent_required")
    } else {
        let direct = in_process_hop(&sub.endpoint, &state.cfg.own_relay_hosts);
        match (route, direct) {
            (Route::WebPush, Some(hop)) => match in_process_target(state, &hop) {
                Some(target) => {
                    state.metrics.record_own_relay_shortcut(target.leg());
                    web_push::send_in_process(state, sub, envelope, target).await
                }
                None => web_push::send(state, sub, envelope).await,
            },
            (Route::WebPush, None) => web_push::send(state, sub, envelope).await,
            (Route::LegacyApns, _) => apns::send(state, sub, envelope).await,
            (Route::LegacyFcm, _) => fcm::send(state, sub, envelope).await,
        }
    };
    state.metrics.record_send(
        provider_of(platform),
        result_of(&outcome),
        elapsed_ms(started_ms),
    );
    state
        .metrics
        .record_delivery_route(route_label(route), result_of(&outcome));
    outcome
}

fn relay_consent_missing(state: &AppState, endpoint: &str) -> bool {
    !state.relay_consent.accepted()
        && own_relay::is_managed(endpoint, &state.cfg.managed_relay_hosts)
}

fn in_process_hop(endpoint: &str, hosts: &[String]) -> Option<own_relay::Hop> {
    own_relay::parse(endpoint, hosts)
        .filter(|hop| matches!(hop.leg, own_relay::Leg::Apns | own_relay::Leg::Fcm))
}

fn in_process_target<'a>(
    state: &'a AppState,
    hop: &'a own_relay::Hop,
) -> Option<web_push::InProcess<'a>> {
    match hop.leg {
        own_relay::Leg::Apns => relay::ApnsTarget::resolve(
            state.cfg.apns.as_ref(),
            &hop.app_id,
            hop.environment,
            &hop.device_token,
        )
        .map(web_push::InProcess::Apns),
        own_relay::Leg::Fcm => {
            relay::FcmTarget::resolve(state.cfg.fcm.as_ref(), &hop.app_id, &hop.device_token)
                .map(web_push::InProcess::Fcm)
        }
        own_relay::Leg::ApnsVoip => None,
    }
}

fn route_label(route: Route) -> DeliveryRoute {
    match route {
        Route::WebPush => DeliveryRoute::WebPush,
        Route::LegacyApns => DeliveryRoute::LegacyApns,
        Route::LegacyFcm => DeliveryRoute::LegacyFcm,
    }
}

pub fn provider_of(platform: Platform) -> Provider {
    match platform {
        Platform::WebPush => Provider::WebPush,
        Platform::AndroidUnifiedPush => Provider::UnifiedPush,
        Platform::AndroidFcm => Provider::Fcm,
        Platform::IosApns => Provider::Apns,
        Platform::IosApnsVoip => Provider::ApnsVoip,
    }
}

fn result_of(outcome: &SendOutcome) -> SendResult {
    match outcome {
        SendOutcome::Accepted => SendResult::Accepted,
        SendOutcome::TokenInvalid { .. } => SendResult::TokenInvalid,
        SendOutcome::Permanent { .. } => SendResult::Permanent,
        SendOutcome::Transient { .. } => SendResult::Transient,
        SendOutcome::Deferred => SendResult::Deferred,
    }
}

#[cfg(test)]
mod consent_tests {
    use super::*;
    use crate::config::DeliveryConfig;
    use crate::server::AppState;

    const TOKEN: &str = "3dbc5a5ef1a1c1666afc26f466e1b3ebaaf4c66d92dddeb0fd1b69c49641d4cd";

    fn managed_endpoint() -> String {
        format!("https://push.fluxer.com/relay/v1/apns/stable/production/{TOKEN}")
    }

    fn state(relay_consent_accepted: bool) -> AppState {
        let cfg = DeliveryConfig::load_from_iter([
            ("FLUXER_INTERNAL_API_ENDPOINT", "http://127.0.0.1:8080"),
            ("FLUXER_GATEWAY_RPC_AUTH_TOKEN", "rpc-token"),
            ("FLUXER_VAPID_EMAIL", "ops@fluxer.com"),
            ("FLUXER_VAPID_PUBLIC_KEY", "BHIbdKs24FdPkOQS7hbeg3adceLS0IqlKsn71ywEe6kbeopeFFiG3lkvJac7BVqkuk7mxwEa555O2FXV3HLt56w"),
            ("FLUXER_VAPID_PRIVATE_KEY", "cs24JvXSxHiqJQgkJNocJFAdzJpPmpfU9xD-fDpn3tw"),
            (
                "FLUXER_PUSH_SERVICE_RELAY_CONSENT_ACCEPTED",
                if relay_consent_accepted {
                    "true"
                } else {
                    "false"
                },
            ),
        ])
        .expect("the delivery config loads");
        AppState::try_new(cfg).expect("the delivery state builds")
    }

    fn subscription(endpoint: &str) -> Subscription {
        Subscription {
            subscription_id: "sub-1".to_owned(),
            endpoint: endpoint.to_owned(),
            p256dh_key: None,
            auth_key: None,
            platform: Some("web_push".to_owned()),
            app_id: None,
            provider_environment: None,
            thread_channels: false,
        }
    }

    async fn outcome_of(relay_consent_accepted: bool, endpoint: &str) -> SendOutcome {
        let state = state(relay_consent_accepted);
        send(&state, &subscription(endpoint), &Value::Null).await
    }

    #[tokio::test]
    async fn a_managed_relay_send_waits_for_the_operator_to_accept_the_notice() {
        assert_eq!(
            outcome_of(false, &managed_endpoint()).await,
            SendOutcome::permanent("relay_consent_required")
        );
    }

    #[tokio::test]
    async fn an_instance_config_that_has_not_accepted_still_refuses_the_send() {
        let state = state(false);
        state.relay_consent.update(&serde_json::json!({
            "config_version": 1,
            "relay_consent_accepted": false,
        }));
        assert_eq!(
            send(&state, &subscription(&managed_endpoint()), &Value::Null).await,
            SendOutcome::permanent("relay_consent_required")
        );
    }
}
