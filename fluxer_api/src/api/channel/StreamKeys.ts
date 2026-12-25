// SPDX-License-Identifier: AGPL-3.0-or-later

export type ParsedStreamKey =
	| {format: 'owner'; guildId?: string; channelId: string; ownerId: string}
	| {format: 'connection'; guildId?: string; channelId: string; connectionId: string};

const SNOWFLAKE = /^[1-9][0-9]*$/;

export function parseStreamKey(streamKey: string): ParsedStreamKey | null {
	const parts = streamKey.split(':');
	const [first, second, third, fourth] = parts;
	if (first === 'guild' && parts.length === 4) {
		if (!isSnowflake(second) || !isSnowflake(third) || !isSnowflake(fourth)) return null;
		return {format: 'owner', guildId: second, channelId: third, ownerId: fourth};
	}
	if (first === 'call' && parts.length === 3) {
		if (!isSnowflake(second) || !isSnowflake(third)) return null;
		return {format: 'owner', channelId: second, ownerId: third};
	}
	if (parts.length !== 3 || !second || !third) return null;
	if (!/^[0-9]+$/.test(second)) return null;
	if (first === 'dm') return {format: 'connection', channelId: second, connectionId: third};
	if (!first || !/^[0-9]+$/.test(first)) return null;
	return {format: 'connection', guildId: first, channelId: second, connectionId: third};
}

function isSnowflake(value: string | undefined): value is string {
	return value !== undefined && SNOWFLAKE.test(value);
}
