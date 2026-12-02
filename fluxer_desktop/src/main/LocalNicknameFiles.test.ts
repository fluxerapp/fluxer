// SPDX-License-Identifier: AGPL-3.0-or-later

import {promises as fs} from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import {readLocalNicknames, writeLocalNickname} from '@electron/main/LocalNicknameFiles';
import {afterEach, beforeEach, describe, expect, it} from 'vitest';

describe('local nickname files', () => {
	let configDirectory: string;

	beforeEach(async () => {
		configDirectory = await fs.mkdtemp(path.join(os.tmpdir(), 'fluxer-local-nicknames-'));
	});

	afterEach(async () => {
		await fs.rm(configDirectory, {recursive: true, force: true});
	});

	it('loads a missing guild file as an empty nickname map', async () => {
		await expect(readLocalNicknames(configDirectory, '123456789')).resolves.toEqual({});
	});

	it('round-trips Unicode nicknames through the guild config file', async () => {
		await writeLocalNickname(configDirectory, '123456789', '987654321', 'Møøse 🫎');

		await expect(readLocalNicknames(configDirectory, '123456789')).resolves.toEqual({
			'987654321': 'Møøse 🫎',
		});
	});

	it('clears only the selected user nickname', async () => {
		await writeLocalNickname(configDirectory, '123456789', '111', 'First');
		await writeLocalNickname(configDirectory, '123456789', '222', 'Second');

		await expect(writeLocalNickname(configDirectory, '123456789', '111', null)).resolves.toEqual({
			'222': 'Second',
		});
		await expect(readLocalNicknames(configDirectory, '123456789')).resolves.toEqual({'222': 'Second'});
	});

	it.each([
		['not JSON', 'not-json'],
		['an array', '[]'],
		['a nonnumeric user ID', '{"not-a-user":"Name"}'],
		['an overlong stored nickname', `{"123":${JSON.stringify('x'.repeat(33))}}`],
	])('rejects %s in an existing config', async (_description, contents) => {
		await fs.writeFile(path.join(configDirectory, 'nickname_123456789.conf'), contents, 'utf8');

		await expect(readLocalNicknames(configDirectory, '123456789')).rejects.toThrow();
	});

	it('rejects an overlong nickname before writing', async () => {
		await expect(writeLocalNickname(configDirectory, '123456789', '987654321', 'x'.repeat(33))).rejects.toThrow(
			'32 characters',
		);
	});

	it.each([
		['guild', 'guild-123', '987654321'],
		['user', '123456789', '../user'],
	])('rejects a nonnumeric %s ID', async (_description, guildId, userId) => {
		await expect(writeLocalNickname(configDirectory, guildId, userId, 'Name')).rejects.toThrow('numeric');
	});
});
