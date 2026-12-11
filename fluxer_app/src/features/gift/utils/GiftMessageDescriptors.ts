// SPDX-License-Identifier: AGPL-3.0-or-later

import {msg} from '@lingui/core/macro';

export const GIFT_NOT_FOUND_TITLE_DESCRIPTOR = msg({
	message: 'Gift not found',
	comment: 'Title for gift claim or redemption errors when the gift code does not exist or cannot be found.',
});
export const GIFT_ALREADY_REDEEMED_TITLE_DESCRIPTOR = msg({
	message: 'Gift already redeemed',
	comment: 'Title for gift claim or redemption errors when the gift code was already claimed.',
});
export const FAILED_TO_REDEEM_GIFT_DESCRIPTOR = msg({
	message: "Couldn't redeem gift",
	comment: 'Generic gift redemption failure title or toast.',
});
export const GIFT_LINK_EXPIRED_DESCRIPTOR = msg({
	message: 'This gift link has expired.',
	comment: 'Shown on a gift and as a claim error when the sender set the gift link to stop working after a time.',
});
export const GIFT_FOR_SOMEONE_ELSE_DESCRIPTOR = msg({
	message: 'This gift is for someone else.',
	comment: 'Shown on a gift and as a claim error when the sender chose one specific person who can claim it.',
});
export const GIFT_COMMUNITY_MEMBERS_ONLY_DESCRIPTOR = msg({
	message: 'Only members of {communityName} can claim this gift.',
	comment:
		'Shown on a gift and as a claim error when the sender chose that only members of one community can claim it. communityName is the community name.',
});
export const GIFT_COMMUNITY_MEMBERS_ONLY_UNKNOWN_DESCRIPTOR = msg({
	message: 'Only members of the community this gift is for can claim it.',
	comment: 'Claim error when only members of one community can claim a gift and the community name is not known.',
});
export const GIFT_NON_PREMIUM_ONLY_DESCRIPTOR = msg({
	message: "This gift is for people who don't have {premiumProductName} yet.",
	comment:
		'Shown on a gift and as a claim error when the sender chose that people who already have the paid plan cannot claim it. premiumProductName is the paid plan name.',
});
export const GIFT_FOR_USER_DESCRIPTOR = msg({
	message: 'For {userTag}',
	comment: 'Line on a gift that says which one person can claim it. userTag is the display name of that person.',
});
export const GIFT_FOR_COMMUNITY_MEMBERS_DESCRIPTOR = msg({
	message: 'For members of {communityName}',
	comment: 'Line on a gift that says only members of one community can claim it. communityName is the community name.',
});
export const GIFT_FOR_ANYONE_DESCRIPTOR = msg({
	message: 'Anyone with the link',
	comment: 'Line in the gift list that says anyone who has the gift link can claim it.',
});
export const GIFT_ONLY_WITHOUT_PREMIUM_DESCRIPTOR = msg({
	message: 'Only people without {premiumProductName}',
	comment:
		'Gift claim rule label. When on, people who already have the paid plan cannot claim the gift. premiumProductName is the paid plan name.',
});
export const GIFT_BUSY_DESCRIPTOR = msg({
	message: 'Someone is claiming this gift right now. Try again in a moment.',
	comment: 'Error when the sender changes a gift while another person is claiming it at the same moment.',
});
export const GIFT_UPDATE_FAILED_TITLE_DESCRIPTOR = msg({
	message: "Couldn't update gift",
	comment: 'Title of the error shown when changing a gift link or who can claim a gift fails.',
});
export const MANAGE_GIFT_DESCRIPTOR = msg({
	message: 'Manage gift',
	comment: 'Button on a gift the viewer sent. Opens the gift list in settings at that gift.',
});
export const GIFT_LINK_EXPIRES_DESCRIPTOR = msg({
	message: 'Link stops working {relativeTime}',
	comment:
		'Line in the gift list saying when a gift link stops working. relativeTime is a localised relative time such as "in 3 days" or "in 2 hours".',
});
export const GIFT_LINK_EXPIRED_SHORT_DESCRIPTOR = msg({
	message: 'Link expired',
	comment: 'Line in the gift list when the gift link has stopped working. The gift itself can still be sent again.',
});
export const GIFT_NEW_LINK_MADE_DESCRIPTOR = msg({
	message: 'New link made. The old link no longer works.',
	comment: 'Toast after making a new gift link.',
});
