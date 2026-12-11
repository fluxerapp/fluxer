// SPDX-License-Identifier: AGPL-3.0-or-later

import GuildMembers from '@app/features/member/state/GuildMembers';
import Users from '@app/features/user/state/Users';
import {type MentionReplyPreference, MentionReplyPreferences} from '@fluxer/constants/src/UserConstants';

export interface MentionReplyRule {
	defaultMention: boolean | null;
	strict: boolean;
}

const MENTION_REPLY_RULES: Record<MentionReplyPreference, MentionReplyRule> = {
	[MentionReplyPreferences.NO_PREFERENCE]: {defaultMention: null, strict: false},
	[MentionReplyPreferences.PREFER_MENTION]: {defaultMention: true, strict: true},
	[MentionReplyPreferences.PREFER_NO_MENTION]: {defaultMention: false, strict: true},
	[MentionReplyPreferences.PREFER_MENTION_NO_WARNING]: {defaultMention: true, strict: false},
	[MentionReplyPreferences.PREFER_NO_MENTION_NO_WARNING]: {defaultMention: false, strict: false},
};

export function getMentionReplyRule(preference: number): MentionReplyRule {
	return (
		MENTION_REPLY_RULES[preference as MentionReplyPreference] ??
		MENTION_REPLY_RULES[MentionReplyPreferences.NO_PREFERENCE]
	);
}

export function resolveMentionReplyPreference(params: {
	authorId: string;
	guildId: string | null | undefined;
}): MentionReplyPreference {
	const {authorId, guildId} = params;
	if (guildId) {
		const member = GuildMembers.getMember(guildId, authorId);
		if (member && member.mentionFlags !== MentionReplyPreferences.NO_PREFERENCE) {
			return member.mentionFlags;
		}
	}
	const author = Users.getUser(authorId);
	return (author?.mentionFlags ?? MentionReplyPreferences.NO_PREFERENCE) as MentionReplyPreference;
}

export function isReplyMentionPreferenceConflict(mentioning: boolean, preference: MentionReplyPreference): boolean {
	const rule = getMentionReplyRule(preference);
	return rule.strict && mentioning !== rule.defaultMention;
}

export function getDefaultReplyMention(params: {
	authorId: string;
	isOwnMessage: boolean;
	guildId: string | null | undefined;
	suppressMention: boolean;
}): boolean {
	const {authorId, isOwnMessage, guildId, suppressMention} = params;
	if (isOwnMessage || !guildId) {
		return false;
	}
	const rule = getMentionReplyRule(resolveMentionReplyPreference({authorId, guildId}));
	if (rule.defaultMention !== null) return rule.defaultMention;
	return !suppressMention;
}
