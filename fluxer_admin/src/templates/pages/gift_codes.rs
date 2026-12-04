// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::{
    api::types::{AdminGiftCodeResponse, PremiumBranding},
    config::AdminConfig,
    middleware::auth::AuthContext,
    templates::{
        components::{
            form::{
                FORM_INPUT_CLASS, FORM_SELECT_CLASS, FORM_TEXTAREA_CLASS, csrf_input,
                danger_button, form_actions, form_field_group, submit_button,
            },
            page_container::{card, detail_row, page_header},
        },
        layout::admin_layout,
    },
};
use maud::{Markup, html};

pub const MAX_GIFT_CODES: u32 = 100;
const DEFAULT_GIFT_COUNT: u32 = 10;

pub struct GiftCodesPremium {
    pub name: String,
    pub needs_mirror_mode: bool,
}

impl GiftCodesPremium {
    pub fn from_branding(self_hosted: bool, branding: Option<&PremiumBranding>) -> Self {
        let default_name = if self_hosted { "Premium" } else { "Plutonium" };
        Self {
            name: branding
                .and_then(|branding| branding.name.as_deref())
                .unwrap_or(default_name)
                .to_owned(),
            needs_mirror_mode: self_hosted
                && branding.is_some_and(|branding| !branding.premium_enabled),
        }
    }
}

pub enum GiftCodeLookup {
    None,
    Found(Box<AdminGiftCodeResponse>),
    NotFound(String),
    Failed(String),
}

fn optional_text(value: Option<&str>) -> Markup {
    html! {
        @match value {
            Some(value) => span class="font-mono" { (value) },
            None => span class="text-neutral-400" { "None" },
        }
    }
}

fn yes_no(value: bool) -> Markup {
    html! { (if value { "Yes" } else { "No" }) }
}

fn gift_state_label(gift: &AdminGiftCodeResponse) -> &'static str {
    if gift.revoked {
        return "Revoked";
    }
    match gift.state.as_str() {
        "held" => "Ready to send, no link",
        "shared" if gift.link_only => "Sent, link works",
        "shared" => "Older gift, the code itself works for anyone",
        "expired" => "Link expired",
        "redeemed" => "Claimed",
        _ => "Unknown",
    }
}

fn gift_code_detail(base: &str, csrf_token: &str, gift: &AdminGiftCodeResponse) -> Markup {
    let can_stop =
        !gift.revoked && gift.redeemed_at.is_none() && (gift.has_link || !gift.link_only);
    let duration = format!("{} {}", gift.duration_quantity, gift.duration_type);
    html! {
        div class="flex flex-col gap-4" {
            h2 class="text-xl font-semibold text-neutral-900" { "Gift code" }
            dl class="divide-y divide-neutral-100" {
                (detail_row("Code", html! { span class="font-mono" { (gift.code) } }))
                (detail_row("State", html! { (gift_state_label(gift)) }))
                (detail_row("Duration", html! { (duration) }))
                (detail_row("Owner", html! {
                    a class="font-mono underline" href={(base) "/users/" (gift.created_by_user_id)} {
                        (gift.created_by_user_id)
                    }
                }))
                (detail_row("Created", html! { (gift.created_at) }))
                (detail_row("Payment intent", optional_text(gift.stripe_payment_intent_id.as_deref())))
                (detail_row("Link only", yes_no(gift.link_only)))
                (detail_row("Link made", optional_text(gift.link_created_at.as_deref())))
                (detail_row("Link stops working", optional_text(gift.link_expires_at.as_deref())))
                (detail_row("Only for user", optional_text(gift.recipient_user_id.as_deref())))
                (detail_row("Only for members of community", optional_text(gift.recipient_guild_id.as_deref())))
                (detail_row("Only people without premium", yes_no(gift.non_premium_only)))
                (detail_row("Claimed by", match gift.redeemed_by_user_id.as_deref() {
                    Some(user_id) => html! {
                        a class="font-mono underline" href={(base) "/users/" (user_id)} { (user_id) }
                    },
                    None => optional_text(None),
                }))
                (detail_row("Claimed", optional_text(gift.redeemed_at.as_deref())))
                (detail_row("IP country at claim", optional_text(gift.redeemed_geoip_country_code.as_deref())))
                (detail_row("Billing country at claim", optional_text(gift.redeemed_billing_country_code.as_deref())))
            }
            @if can_stop {
                form method="post" action={(base) "/gift-codes/stop-link"} {
                    (csrf_input(csrf_token))
                    input type="hidden" name="code" value=(gift.code);
                    p class="mb-3 text-sm text-neutral-600" {
                        "Stopping the link makes the gift ready to send again. Nobody but the owner can \
                         claim it until the owner makes a new link."
                    }
                    (form_actions(html! { (danger_button("Stop link")) }))
                }
            }
        }
    }
}

pub fn gift_codes_page(
    config: &AdminConfig,
    auth: &AuthContext,
    csrf_token: &str,
    premium: &GiftCodesPremium,
    generated_codes: Option<&[String]>,
    lookup: &GiftCodeLookup,
) -> Markup {
    let base = &config.base_path;
    let codes_value = generated_codes.map(|c| c.join("\n")).unwrap_or_default();
    let description = format!(
        "Create one-use {} gift URLs that last for a set time or for life.",
        premium.name
    );

    let content = html! {
        (page_header("Gift Codes", Some(&description)))

        @if premium.needs_mirror_mode {
            (card(html! {
                p class="text-sm text-amber-700" {
                    "The premium model is Everyone, so every member already has " (premium.name)
                    " and gift codes cannot be generated or redeemed. Switch the premium model to \
                     Mirror in Instance Config to use gift codes."
                }
            }))
        }

        (card(html! {
            form class="flex flex-col gap-4" method="get" action={(base) "/gift-codes"} {
                h2 class="text-xl font-semibold text-neutral-900" { "Look up a gift code" }
                (form_field_group(
                    "Gift code or link", "gift-lookup", false, None,
                    Some("Paste the gift code, a gift link or the code at the end of a link."),
                    html! {
                        input type="text" id="gift-lookup" name="lookup" autocomplete="off"
                            value=(match lookup {
                                GiftCodeLookup::Found(gift) => gift.code.as_str(),
                                GiftCodeLookup::NotFound(code) | GiftCodeLookup::Failed(code) => code.as_str(),
                                GiftCodeLookup::None => "",
                            })
                            class=(FORM_INPUT_CLASS);
                    },
                ))
                (form_actions(html! { (submit_button("Look up")) }))
            }
        }))

        @match lookup {
            GiftCodeLookup::Found(gift) => (card(gift_code_detail(base, csrf_token, gift))),
            GiftCodeLookup::NotFound(code) => (card(html! {
                p class="text-sm text-neutral-700" { "No gift code or link matches " span class="font-mono" { (code) } "." }
            })),
            GiftCodeLookup::Failed(_) => (card(html! {
                p class="text-sm text-red-700" { "The gift code couldn't be loaded. Try again." }
            })),
            GiftCodeLookup::None => {},
        }

        (card(html! {
            div class="flex flex-col gap-4" {
                h2 class="text-xl font-semibold text-neutral-900" {
                    "Generate Gift Codes"
                }
                form id="gift-form" method="post" action={(base) "/gift-codes"} {
                    (csrf_input(csrf_token))
                    div class="flex flex-col gap-4" {
                        (form_field_group(
                            "Number of codes", "gift-count-slider", true, None,
                            Some(&format!("Range: 1-{MAX_GIFT_CODES}")),
                            html! {
                                input type="number" id="gift-count-slider" name="count"
                                    value=(DEFAULT_GIFT_COUNT) min="1"
                                    max=(MAX_GIFT_CODES) required
                                    class=(FORM_INPUT_CLASS);
                            },
                        ))

                        div class="grid grid-cols-1 gap-4 sm:grid-cols-2" {
                            (form_field_group(
                                "Duration quantity", "gift-duration-quantity",
                                true, None,
                                Some("Use a positive whole number."),
                                html! {
                                    input type="number" id="gift-duration-quantity"
                                        name="duration_quantity" value="1" min="1"
                                        max="3650" required
                                        class=(FORM_INPUT_CLASS);
                                },
                            ))
                            (form_field_group(
                                "Duration unit", "gift-duration-type",
                                true, None,
                                Some("Days, weeks, months, years, or lifetime. \
                                      Lifetime ignores the quantity."),
                                html! {
                                    select id="gift-duration-type" name="duration_type"
                                        required class=(FORM_SELECT_CLASS) {
                                        option value="days" { "Days" }
                                        option value="weeks" { "Weeks" }
                                        option value="months" selected { "Months" }
                                        option value="years" { "Years" }
                                        option value="lifetime" { "Lifetime" }
                                    }
                                },
                            ))
                        }

                        (form_actions(html! {
                            (submit_button("Generate Codes"))
                        }))

                        (form_field_group(
                            "Generated URLs", "gift-generated-urls", false, None,
                            Some("Copy one URL per line. Codes are shown only \
                                  after generation."),
                            html! {
                                textarea id="gift-generated-urls" name="generated_urls"
                                    readonly rows="10"
                                    placeholder="Generated gift URLs will appear here."
                                    class=(FORM_TEXTAREA_CLASS) {
                                    (codes_value)
                                }
                            },
                        ))
                    }
                }
            }
        }))
    };
    admin_layout(config, auth, "Gift Codes", "gift-codes", None, content)
}
