// SPDX-License-Identifier: AGPL-3.0-or-later

import {createHmac} from 'node:crypto';
import type {GuildID} from '@app/api/BrandedTypes';
import {Config} from '@app/api/Config';
import {getSameIpDecisionKey, normalizeIpString} from '@fluxer/ip_utils/src/IpAddress';

const GUILD_BAN_HASH_KEY_LABEL = 'guild-ban-v1';

function guildBanHash(guildId: GuildID, kind: 'email' | 'ip', value: string): string {
	const key = createHmac('sha256', Config.auth.addressHashSecret).update(GUILD_BAN_HASH_KEY_LABEL).digest();
	return createHmac('sha256', key).update(`${guildId}:${kind}:${value}`).digest('base64url').slice(0, 22);
}

export function hashGuildBanEmail(guildId: GuildID, email: string): string {
	return guildBanHash(guildId, 'email', email.trim().toLowerCase());
}

export function hashGuildBanIp(guildId: GuildID, ip: string): string {
	return guildBanHash(guildId, 'ip', getSameIpDecisionKey(ip) ?? `raw:${normalizeIpString(ip)}`);
}
