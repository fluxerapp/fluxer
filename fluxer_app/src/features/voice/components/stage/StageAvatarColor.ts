// SPDX-License-Identifier: AGPL-3.0-or-later

import type {Channel} from '@app/features/channel/models/Channel';
import GuildMembers from '@app/features/member/state/GuildMembers';
import type {User} from '@app/features/user/models/User';
import {getPlaceholderAvatarColor} from '@app/features/voice/components/GetPlaceholderAvatarColor';
import {isFluxerVoiceSwitchOn} from '@app/features/voice/state/FluxerVoiceSwitch';
import type React from 'react';

export function stageAvatarColorStyle(
	user: User | null | undefined,
	channel: Channel,
): React.CSSProperties | undefined {
	const member =
		user && channel.guildId && isFluxerVoiceSwitchOn() ? GuildMembers.getMember(channel.guildId, user.id) : null;
	const color = getPlaceholderAvatarColor(user, member, '');
	if (color === '') return undefined;
	return {'--stage-avatar-color': color} as React.CSSProperties;
}
