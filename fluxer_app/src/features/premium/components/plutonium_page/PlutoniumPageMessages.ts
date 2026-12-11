// SPDX-License-Identifier: AGPL-3.0-or-later

import {msg} from '@lingui/core/macro';

export const MONTHLY_PRICE_DESCRIPTOR = msg({
	message: '{monthlyPrice}/mo',
	comment:
		'Compact monthly price on the Plutonium page hero. Preserve the monthlyPrice placeholder exactly. The price is shown bold and any text around it in a lighter style, so keep the period words outside the placeholder.',
});
export const YEARLY_PRICE_DESCRIPTOR = msg({
	message: '{yearlyPrice}/yr',
	comment:
		'Compact yearly price on the Plutonium page hero. Preserve the yearlyPrice placeholder exactly. The price is shown bold and any text around it in a lighter style, so keep the period words outside the placeholder.',
});
export const YEARLY_PLAN_DESCRIPTOR = msg({
	message: 'Yearly',
	comment: 'Title of the yearly plan in the Plutonium page plan panel, shown above the yearly price.',
});
export const MONTHLY_PLAN_DESCRIPTOR = msg({
	message: 'Monthly',
	comment: 'Title of the monthly plan in the Plutonium page plan panel, shown above the monthly price.',
});
export const STREAM_BADGE_DESCRIPTOR = msg({
	message: '{resolution} {fps} FPS',
	comment:
		'Badge on the Plutonium page screen share illustration. resolution is a technical token such as 1080p or 4K. fps is the frame rate. FPS is a technical token.',
});
export const PRICE_SAVING_DESCRIPTOR = msg({
	message: 'Paying yearly costs {percent}% less than paying monthly.',
	comment:
		'Plain line under the prices on the Plutonium page hero. percent is a whole number such as 17. Keep it a calm statement of fact, not a sales prompt.',
});
export const PREMIUM_INFO_LINK_DESCRIPTOR = msg({
	message: 'Learn more about {premiumProductName}',
	comment:
		'Link under the Plutonium page hero buttons on self-hosted instances. premiumProductName is the paid tier name set by the instance. Opens a page about the tier that the instance admin chose.',
});
export const SUBSCRIBE_YEARLY_DESCRIPTOR = msg({
	message: 'Subscribe yearly',
	comment: 'Plutonium page button that starts a yearly subscription checkout.',
});
export const SUBSCRIBE_MONTHLY_DESCRIPTOR = msg({
	message: 'Subscribe monthly',
	comment: 'Plutonium page button that starts a monthly subscription checkout.',
});
export const GIFT_PLUTONIUM_DESCRIPTOR = msg({
	message: 'Gift {premiumProductName}',
	comment: 'Plutonium page button that opens the gift purchase dialog. premiumProductName is the paid tier name.',
});
export const REDEEM_GIFT_CODE_DESCRIPTOR = msg({
	message: 'Redeem a gift code',
	comment: 'Plutonium page link that opens the gift code redemption settings.',
});
export const HERO_LEAD_DESCRIPTOR = msg({
	message:
		'{premiumProductName} is the main way people support {productName}. You get higher limits and a few extras on your own account in return.',
	comment:
		'Plutonium page hero text for people without the paid tier on fluxer.com. premiumProductName is the paid tier name and productName is the app name.',
});
export const MEMBER_DESCRIPTOR = msg({
	message: "You're a {premiumProductName} member.",
	comment:
		'Plutonium page text for members on a self-hosted instance. premiumProductName is the paid tier name set by the instance.',
});
export const MEMBER_THANKS_DESCRIPTOR = msg({
	message: "You're a {premiumProductName} member. Thanks for supporting an independent communication platform.",
	comment: 'Plutonium page hero subtitle for members. premiumProductName is the paid tier name.',
});
export const VISIONARY_THANKS_DESCRIPTOR = msg({
	message: "You're a Visionary. Your perks never expire, and gifts for friends are always available.",
	comment: 'Plutonium page hero subtitle for lifetime Visionary members.',
});
export const GIFTED_THANKS_DESCRIPTOR = msg({
	message: 'Someone gifted you {premiumProductName}. Your perks stay active until {date}.',
	comment: 'Plutonium page hero subtitle for gifted members. date is a formatted calendar date.',
});
export const LAPSED_DESCRIPTOR = msg({
	message: 'Your {premiumProductName} perks have ended. Subscribe again to bring them back.',
	comment: 'Plutonium page hero subtitle when a subscription has ended. premiumProductName is the paid tier name.',
});
export const GRACE_DESCRIPTOR = msg({
	message: 'We could not renew your subscription. Update your payment method to keep your perks.',
	comment: 'Plutonium page hero subtitle while a failed renewal is in its grace period.',
});
export const GIFT_GRACE_DESCRIPTOR = msg({
	message: 'Your gift time has ended. Subscribe to keep {premiumProductName}.',
	comment:
		'Plutonium page hero subtitle while gifted premium time is in its short grace period after ending. premiumProductName is the paid tier name.',
});
export const REDEEM_ONLY_DESCRIPTOR = msg({
	message: 'Have a gift code? Redeem it to unlock {premiumProductName}.',
	comment:
		'Plutonium page hero text on an instance where the paid tier cannot be bought, only redeemed. premiumProductName is the paid tier name.',
});
export const ABOUT_COMPANY_DESCRIPTOR = msg({
	message:
		"Fluxer is made by Fluxer Platform AB, a small independent company in Sweden. We have no venture capital, and we won't take any. Fluxer is paid for by the people who use it and choose to support it.",
	comment:
		'Quote from the founder of Fluxer on the Plutonium page, shown above his photo and name. Keep Fluxer Platform AB unchanged. Only shown on fluxer.com.',
});
export const ABOUT_FOUNDER_ROLE_DESCRIPTOR = msg({
	message: 'Creator of Fluxer',
	comment:
		'Role shown under the name Hampus Kraft, the founder of Fluxer, below his quote on the Plutonium page. Keep Fluxer unchanged. Only shown on fluxer.com.',
});
export const ABOUT_LINK_DESCRIPTOR = msg({
	message: 'Why Fluxer has Plutonium',
	comment: 'Link at the end of the Plutonium page section about the company. Opens a help article on the website.',
});
export const SHOWCASE_STREAM_DESCRIPTOR = msg({
	message: 'Screen share in up to {resolution} at {fps} fps',
	comment:
		'Caption under a Plutonium page illustration of a screen share. resolution is a video size such as 4K or 1080p, fps is a number such as 120.',
});
export const SHOWCASE_UPLOAD_TITLE_DESCRIPTOR = msg({
	message: 'Send files up to {size}',
	comment:
		'Caption on the Plutonium page about upload size, used under an illustration and in the list of free features. size is a formatted size such as 500 MB.',
});
export const ADDS_TITLE_DESCRIPTOR = msg({
	message: 'What {premiumProductName} adds',
	comment:
		'Heading of the Plutonium page list of everything the paid tier changes on your account. premiumProductName is the paid tier name.',
});
export const FREE_COLUMN_DESCRIPTOR = msg({
	message: 'Free',
	comment:
		'Label for the free tier value in the Plutonium page list of what the paid tier adds, shown before a number such as 2,000.',
});
export const VIDEO_QUALITY_VALUE_DESCRIPTOR = msg({
	message: '{resolution} at {fps} fps',
	comment:
		'Video quality value on the Plutonium page, such as "720p at 30 fps". resolution is a video size such as 4K or 720p, fps is a number.',
});
export const TAG_FOOTNOTE_DESCRIPTOR = msg({
	message:
		"You can only pick a tag that nobody else with the same username already has. Usernames aren't case sensitive, so Mina#4821 and mina#4821 count as the same.",
	comment: 'Footnote on the Plutonium page about custom username tags. Keep Mina#4821 and mina#4821 unchanged.',
});
export const TAG_FOOTNOTE_VISIONARY_DESCRIPTOR = msg({
	message: 'The #0000 tag is reserved for {productName} Visionary members. {visionaryLink}.',
	comment:
		'Second part of the Plutonium page footnote about custom username tags. Keep #0000 unchanged. visionaryLink is a link whose text is "Learn more about Visionary". Only shown on fluxer.com.',
});
export const TAG_FOOTNOTE_LINK_DESCRIPTOR = msg({
	message: 'Learn more about Visionary',
	comment: 'Link text in the Plutonium page tag footnote. Opens the Visionary help article.',
});
export const TAG_FOOTNOTE_MARKER_DESCRIPTOR = msg({
	message: 'Footnote about custom tags',
	comment: 'Screen reader label for the asterisk that jumps to the custom tag footnote on the Plutonium page.',
});
export const PERK_CUSTOM_TAG_DESCRIPTOR = msg({
	message: 'Pick the 4-digit number after your username',
	comment: 'Plutonium page list item for the custom username tag perk.',
});
export const PERK_PER_COMMUNITY_PROFILES_DESCRIPTOR = msg({
	message: 'A separate profile for each community',
	comment: 'Plutonium page list item for per-community profiles.',
});
export const PERK_PROFILE_BADGE_DESCRIPTOR = msg({
	message: 'Subscriber badge on your profile',
	comment: 'Plutonium page list item for the subscriber badge.',
});
export const PERK_VIDEO_BACKGROUNDS_DESCRIPTOR = msg({
	message: 'Video call backgrounds you can save',
	comment: 'Plutonium page list item for saved video call backgrounds.',
});
export const PERK_ENTRANCE_SOUND_DESCRIPTOR = msg({
	message: 'An entrance sound that plays when you join a voice channel',
	comment: 'Plutonium page list item for the voice channel entrance sound perk.',
});
export const PERK_COMMUNITIES_DESCRIPTOR = msg({
	message: 'Communities you can join',
	comment: 'Plutonium page list item for the community limit.',
});
export const PERK_MESSAGE_CHARACTERS_DESCRIPTOR = msg({
	message: 'Characters in a single message',
	comment: 'Plutonium page list item for the message length limit.',
});
export const PERK_BOOKMARKS_DESCRIPTOR = msg({
	message: 'Messages you can bookmark',
	comment: 'Plutonium page list item for the bookmark limit.',
});
export const PERK_UPLOAD_SIZE_DESCRIPTOR = msg({
	message: 'Largest file you can upload',
	comment: 'Plutonium page list item for the upload size limit.',
});
export const PERK_SAVED_MEDIA_DESCRIPTOR = msg({
	message: 'Media items you can save for later',
	comment: 'Plutonium page list item for the saved media limit.',
});
export const PERK_ANIMATED_EMOJIS_DESCRIPTOR = msg({
	message: 'Use animated emojis in messages',
	comment: 'Plutonium page list item for animated emoji use.',
});
export const PERK_GLOBAL_EXPRESSIONS_DESCRIPTOR = msg({
	message: 'Use custom emojis and stickers in any community',
	comment: 'Plutonium page list item and illustration caption for global emojis and stickers.',
});
export const PERK_SCREEN_SHARE_DESCRIPTOR = msg({
	message: 'Screen share quality',
	comment: 'Plutonium page list item for screen share resolution and frame rate.',
});
export const PERK_CAMERA_DESCRIPTOR = msg({
	message: 'Camera quality',
	comment: 'Plutonium page list item for camera video resolution.',
});
export const PERK_ANIMATED_PROFILE_DESCRIPTOR = msg({
	message: 'Animated avatar and profile banner',
	comment: 'Plutonium page list item and illustration caption for animated avatars and banners.',
});
export const PERK_CUSTOM_THEMES_DESCRIPTOR = msg({
	message: 'Custom themes for the app',
	comment: 'Plutonium page list item for custom themes, in the list of free features.',
});
export const FREE_TITLE_DESCRIPTOR = msg({
	message: 'Free for everyone',
	comment: 'Heading of the Plutonium page section about what every account and every community gets for free.',
});
export const FREE_ACCOUNT_TITLE_DESCRIPTOR = msg({
	message: 'Your account',
	comment: 'Plutonium page heading over the list of what every account gets for free.',
});
export const FREE_COMMUNITY_TITLE_DESCRIPTOR = msg({
	message: 'Every community',
	comment: 'Plutonium page heading over the list of what every community gets for free.',
});
export const FREE_COMMUNITIES_DESCRIPTOR = msg({
	message: 'Join up to {count, plural, one {# community} other {# communities}}',
	comment: 'Plutonium page item in the list of what every account gets for free.',
});
export const FREE_MESSAGE_LENGTH_DESCRIPTOR = msg({
	message: 'Messages up to {count, plural, one {# character} other {# characters}} long',
	comment: 'Plutonium page item in the list of what every account gets for free.',
});
export const FREE_CALLS_DESCRIPTOR = msg({
	message: 'Voice and video calls and screen sharing',
	comment: 'Plutonium page item in the list of what every account gets for free.',
});
export const FREE_EMOJIS_DESCRIPTOR = msg({
	message: '{count, plural, one {# custom emoji} other {# custom emojis}}',
	comment: 'Plutonium page item in the list of what every community gets for free.',
});
export const FREE_STICKERS_DESCRIPTOR = msg({
	message: '{count, plural, one {# sticker} other {# stickers}}',
	comment: 'Plutonium page item in the list of what every community gets for free.',
});
export const FREE_ROLE_ICONS_DESCRIPTOR = msg({
	message: 'Role icons',
	comment: 'Plutonium page item in the list of what every community gets for free.',
});
export const FREE_ANIMATED_ICON_DESCRIPTOR = msg({
	message: 'An animated icon and banner',
	comment:
		'Plutonium page item in the list of what every community gets for free. Means the community icon and banner.',
});
export const FREE_ROLES_DESCRIPTOR = msg({
	message: '{count, plural, one {# role} other {# roles}}',
	comment: 'Plutonium page item in the list of what every community gets for free.',
});
export const FREE_CHANNELS_DESCRIPTOR = msg({
	message: '{count, plural, one {# channel} other {# channels}}',
	comment: 'Plutonium page item in the list of what every community gets for free.',
});
export const FREE_NO_BOOSTS_DESCRIPTOR = msg({
	message: 'There are no boosts. {premiumProductName} only changes your own account.',
	comment:
		'Note under the list of what every community gets for free on the Plutonium page. Boosts means paying to upgrade a community. premiumProductName is the paid tier name.',
});
export const SUPPORT_TITLE_DESCRIPTOR = msg({
	message: 'Other ways to support {productName}',
	comment:
		'Heading of the Plutonium page section about the Operator Pass, donations and gifts. productName is the app name.',
});
export const SUPPORT_LEAD_DESCRIPTOR = msg({
	message:
		'If open source and self-hosting are the parts you care about most, the Operator Pass and donations are good ways to support {productName}.',
	comment: 'Text under the Plutonium page heading about other ways to support the app. productName is the app name.',
});
export const OPERATOR_PASS_TITLE_DESCRIPTOR = msg({
	message: 'Operator Pass',
	comment:
		'Product name of the Operator Pass, shown as a link on the Plutonium page that opens the Operator Pass page on the website.',
});
export const OPERATOR_PASS_BODY_DESCRIPTOR = msg({
	message: 'A one-time purchase that comes with a numbered certificate.',
	comment: 'Short description of the Operator Pass on the Plutonium page.',
});
export const DONATE_TITLE_DESCRIPTOR = msg({
	message: 'Donate',
	comment: 'Link on the Plutonium page that opens the donation page on the website.',
});
export const DONATE_BODY_DESCRIPTOR = msg({
	message: 'Give any amount, once, every month or every year.',
	comment: 'Short description of donations on the Plutonium page.',
});
export const GIFT_BODY_DESCRIPTOR = msg({
	message: 'Gift {premiumProductName} to a friend for a month or a whole year. Gifts never renew.',
	comment: 'Short description of gifts on the Plutonium page. premiumProductName is the paid tier name.',
});
export const CLOSING_BODY_DESCRIPTOR = msg({
	message: 'If you choose to support {productName}, thank you.',
	comment: 'Line above the subscribe buttons at the end of the Plutonium page. productName is the app name.',
});
export const CLOSING_GIFT_BODY_DESCRIPTOR = msg({
	message: 'Your remaining gift time is added after your paid period.',
	comment: 'Line above the subscribe buttons at the end of the Plutonium page for members on gifted time.',
});
export const PURCHASE_BLOCKED_CLAIM_DESCRIPTOR = msg({
	message: 'Claim your account to buy {premiumProductName}.',
	comment:
		'Plutonium page note under disabled buttons for unclaimed accounts. premiumProductName is the paid tier name.',
});
export const PURCHASE_BLOCKED_VERIFY_DESCRIPTOR = msg({
	message: 'Confirm your email to buy {premiumProductName}.',
	comment:
		'Plutonium page note under disabled buttons for unverified accounts. premiumProductName is the paid tier name.',
});
export const PAGE_LABEL_DESCRIPTOR = msg({
	message: '{premiumProductName} page',
	comment: 'Accessible label of the Plutonium page region. premiumProductName is the paid tier name.',
});
