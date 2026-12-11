// SPDX-License-Identifier: AGPL-3.0-or-later

import GuildMembers from '@app/features/member/state/GuildMembers';
import Users from '@app/features/user/state/Users';
import {
	MentionReplyFlags,
	type MentionReplyPreference,
	MentionReplyPreferences,
} from '@fluxer/constants/src/UserConstants';

export interface MentionReplyRule {
	defaultMention: boolean | null;
	strict: boolean;
}

function getDefaultMention(flags: number): boolean | null {
	if ((flags & MentionReplyFlags.PREFER_MENTION) !== 0) return true;
	if ((flags & MentionReplyFlags.PREFER_NO_MENTION) !== 0) return false;
	return null;
}

export function getMentionReplyRule(flags: number): MentionReplyRule {
	const defaultMention = getDefaultMention(flags);
	return {defaultMention, strict: defaultMention !== null && (flags & MentionReplyFlags.NO_WARNING) === 0};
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
