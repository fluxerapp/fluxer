// SPDX-License-Identifier: AGPL-3.0-or-later

import GeoIP from '@app/features/app/state/GeoIP';
import Channels from '@app/features/channel/state/Channels';
import DeveloperOptions from '@app/features/devtools/state/DeveloperOptions';
import Guilds from '@app/features/guild/state/Guilds';
import {getEffectiveChannelMatureContent} from '@app/features/messaging/utils/ContentWarningUtils';
import Users from '@app/features/user/state/Users';

function isInMatureMediaBlurRegion(): boolean {
	const countryCode = DeveloperOptions.mockInUK ? 'GB' : GeoIP.countryCode;
	const regionCode = DeveloperOptions.mockInUK ? null : GeoIP.regionCode;
	if (!countryCode) return false;
	return GeoIP.blurGeos.some(
		(geo) => geo.countryCode === countryCode && (geo.regionCode === null || geo.regionCode === regionCode),
	);
}

export function blursMatureMediaForViewer(): boolean {
	const currentUser = Users.getCurrentUser();
	if (!currentUser || currentUser.matureContentUnlocked) return false;
	return isInMatureMediaBlurRegion();
}

export function isMatureMediaChannel(channelId: string | null | undefined): boolean {
	if (!channelId) return false;
	const requested = Channels.getChannel(channelId);
	const channel = requested?.isThread() && requested.parentId ? Channels.getChannel(requested.parentId) : requested;
	if (!channel) return false;
	if (!channel.guildId) return getEffectiveChannelMatureContent(channel, null);
	const guild = Guilds.getGuild(channel.guildId);
	if (!guild) return false;
	return guild.nsfw || getEffectiveChannelMatureContent(channel, guild);
}

export function shouldBlurMatureMediaForRegion(channelId: string | null | undefined): boolean {
	return isMatureMediaChannel(channelId) && blursMatureMediaForViewer();
}
