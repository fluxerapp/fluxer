// SPDX-License-Identifier: AGPL-3.0-or-later

import type {GuildID} from '@app/api/BrandedTypes';
import {Logger} from '@app/api/Logger';
import type {IKVProvider} from '@pkgs/kv_client/src/IKVProvider';

export type MentionFanoutMode = 'off' | 'shadow' | 'on' | 'drain';

const MODE_KEY = 'mention_fanout:mode';
const GUILDS_KEY = 'mention_fanout:guilds';
const REFRESH_MS = 5000;
const MODES: ReadonlySet<string> = new Set<MentionFanoutMode>(['off', 'shadow', 'on', 'drain']);

interface Snapshot {
	mode: MentionFanoutMode;
	guilds: ReadonlySet<string>;
	readAt: number;
}

let snapshot: Snapshot = {mode: 'off', guilds: new Set(), readAt: 0};

async function read(kv: IKVProvider): Promise<Snapshot> {
	const now = Date.now();
	if (now - snapshot.readAt < REFRESH_MS) return snapshot;
	try {
		const [mode, guilds] = await Promise.all([kv.get(MODE_KEY), kv.smembers(GUILDS_KEY)]);
		snapshot = {
			mode: mode !== null && MODES.has(mode) ? (mode as MentionFanoutMode) : 'off',
			guilds: new Set(guilds),
			readAt: now,
		};
	} catch (error) {
		Logger.warn({error}, 'Could not read the mention fan-out mode, keeping the last one');
		snapshot = {...snapshot, readAt: now};
	}
	return snapshot;
}

export async function mentionFanoutModeFor(kv: IKVProvider, guildId: GuildID): Promise<MentionFanoutMode> {
	const {mode, guilds} = await read(kv);
	if (mode !== 'on' && mode !== 'shadow') return mode;
	return guilds.size === 0 || guilds.has(guildId.toString()) ? mode : 'off';
}

export async function mentionFanoutRunnersEnabled(kv: IKVProvider): Promise<boolean> {
	return (await read(kv)).mode !== 'off';
}
