// SPDX-License-Identifier: AGPL-3.0-or-later

export interface GoLiveStreamKeyParts {
	guildId: string | null;
	channelId: string;
	ownerId: string;
}

const SNOWFLAKE = /^[1-9][0-9]*$/;

export function goLiveStreamKey({guildId, channelId, ownerId}: GoLiveStreamKeyParts): string {
	return guildId === null ? `call:${channelId}:${ownerId}` : `guild:${guildId}:${channelId}:${ownerId}`;
}

export function parseGoLiveStreamKey(streamKey: string): GoLiveStreamKeyParts | null {
	const parts = streamKey.split(':');
	if (parts[0] === 'guild' && parts.length === 4 && parts.slice(1).every(isSnowflake)) {
		return {guildId: parts[1]!, channelId: parts[2]!, ownerId: parts[3]!};
	}
	if (parts[0] === 'call' && parts.length === 3 && parts.slice(1).every(isSnowflake)) {
		return {guildId: null, channelId: parts[1]!, ownerId: parts[2]!};
	}
	return null;
}

function isSnowflake(value: string): boolean {
	return SNOWFLAKE.test(value);
}
