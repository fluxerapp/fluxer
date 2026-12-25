// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GuildMember} from '@app/features/member/models/GuildMember';
import {int2hex} from '@app/features/theme/utils/ColorUtils';
import type {User} from '@app/features/user/models/User';
import {getDefaultAvatarPrimaryColor} from '@app/features/user/utils/AvatarUtils';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';

const toHex = (value: number | null | undefined): string | null => {
	if (value == null) return null;
	return int2hex(value);
};
export const getPlaceholderAvatarColor = (
	user: User | null | undefined,
	member: GuildMember | null,
	fallback: string,
): string => {
	if (!user) return fallback;
	if (!isFluxerVoiceSwitchOn()) return getLiveKitPlaceholderAvatarColor(user, member, fallback);
	const memberAccent = toHex(member?.accentColor);
	if (memberAccent) return memberAccent;
	if (member?.avatar) return toHex(user.accentColor) ?? fallback;
	if (typeof user.avatarColor === 'number') return int2hex(user.avatarColor);
	if (!user.avatar) return int2hex(getDefaultAvatarPrimaryColor(user.id));
	return toHex(user.accentColor) ?? fallback;
};

function getLiveKitPlaceholderAvatarColor(user: User, member: GuildMember | null, fallback: string): string {
	if (typeof user.avatarColor === 'number') return int2hex(user.avatarColor);
	if (!user.avatar && !member?.avatar) {
		return int2hex(getDefaultAvatarPrimaryColor(user.id));
	}
	const accentColor = toHex(member?.accentColor ?? user.accentColor);
	if (accentColor) return accentColor;
	return fallback;
}
