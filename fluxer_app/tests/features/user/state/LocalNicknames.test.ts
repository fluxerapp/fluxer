// SPDX-License-Identifier: AGPL-3.0-or-later

import {
	LocalNicknameCache,
	type LocalNicknameStorage,
} from '@app/features/user/state/LocalNicknameCache';
import {describe, expect, it} from 'vitest';

function deferred<T>(): {promise: Promise<T>; resolve: (value: T) => void} {
	let resolve!: (value: T) => void;
	return {
		promise: new Promise<T>((done) => {
			resolve = done;
		}),
		resolve,
	};
}

describe('LocalNicknameCache', () => {
	it('does not install a stale guild read after the selected guild changes', async () => {
		const first = deferred<Record<string, string>>();
		const second = deferred<Record<string, string>>();
		const storage: LocalNicknameStorage = {
			read: (guildId) => (guildId === '111' ? first.promise : second.promise),
			write: async () => ({}),
		};
		const cache = new LocalNicknameCache(storage);

		const firstLoad = cache.loadGuild('111');
		const secondLoad = cache.loadGuild('222');
		second.resolve({'2': 'Second guild'});
		await secondLoad;
		first.resolve({'1': 'Stale first guild'});
		await firstLoad;

		expect(cache.get('2', '222')).toBe('Second guild');
		expect(cache.get('1', '111')).toBeNull();
	});

	it('installs the returned map after writing an active-guild nickname', async () => {
		const storage: LocalNicknameStorage = {
			read: async () => ({}),
			write: async (_guildId, userId, nickname) => (nickname ? {[userId]: nickname} : {}),
		};
		const cache = new LocalNicknameCache(storage);
		await cache.loadGuild('111');

		await cache.set('111', '9', 'Saved nickname');

		expect(cache.get('9', '111')).toBe('Saved nickname');
	});
});

