// SPDX-License-Identifier: AGPL-3.0-or-later

import type {ChannelID, GuildID, UserID} from '@app/api/BrandedTypes';
import type {IGatewayService} from '@app/api/infrastructure/IGatewayService';
import {Logger} from '@app/api/Logger';
import {Permissions} from '@fluxer/constants/src/ChannelConstants';

export type VoicePermissionReader = Pick<IGatewayService, 'getUserPermissions'>;

const PRIORITY_SPEAKER_BITS = Permissions.PRIORITY_SPEAKER | Permissions.ADMINISTRATOR;

export async function readPrioritySpeaker(
	reader: VoicePermissionReader,
	params: {guildId: GuildID; channelId: ChannelID; userId: UserID},
): Promise<boolean | null> {
	try {
		const permissions = await reader.getUserPermissions(params);
		return (permissions & PRIORITY_SPEAKER_BITS) !== 0n;
	} catch (error) {
		Logger.warn(
			{
				guildId: params.guildId.toString(),
				channelId: params.channelId.toString(),
				userId: params.userId.toString(),
				error,
			},
			'Could not read the priority speaker permission of a fluxer_voice participant',
		);
		return null;
	}
}
