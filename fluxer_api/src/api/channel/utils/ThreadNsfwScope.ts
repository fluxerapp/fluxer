// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID} from '@app/api/BrandedTypes';
import {
	type ContentWarningGuildLike,
	channelToContentWarningView,
	computeEffectiveChannelNsfw,
} from '@app/api/channel/utils/EffectiveContentWarning';
import type {Channel} from '@app/api/models/Channel';
import {ChannelTypes} from '@fluxer/constants/src/ChannelConstants';

type FindChannel = (channelId: ChannelID) => Promise<Channel | null>;

export async function resolveNsfwScopeChannel(channel: Channel, findChannel: FindChannel): Promise<Channel> {
	if (!channel.isThread() || channel.parentId === null) return channel;
	return (await findChannel(channel.parentId)) ?? channel;
}

export async function resolveInheritedParentCategory(
	scopeChannel: Channel,
	findChannel: FindChannel,
): Promise<Channel | null> {
	if (
		scopeChannel.guildId === null ||
		scopeChannel.parentId === null ||
		scopeChannel.nsfwOverride !== null ||
		scopeChannel.type === ChannelTypes.GUILD_CATEGORY
	) {
		return null;
	}
	return findChannel(scopeChannel.parentId);
}

export async function resolveEffectiveChannelNsfw(
	channel: Channel,
	guild: ContentWarningGuildLike | null,
	findChannel: FindChannel,
): Promise<boolean> {
	const scopeChannel = await resolveNsfwScopeChannel(channel, findChannel);
	if (!guild) return scopeChannel.isNsfw;
	const parentCategory = await resolveInheritedParentCategory(scopeChannel, findChannel);
	return computeEffectiveChannelNsfw(
		channelToContentWarningView(scopeChannel),
		parentCategory ? channelToContentWarningView(parentCategory) : null,
		guild,
	);
}
