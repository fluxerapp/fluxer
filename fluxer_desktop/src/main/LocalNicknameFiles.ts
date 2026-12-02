// SPDX-License-Identifier: AGPL-3.0-or-later

import {promises as fs} from 'node:fs';
import path from 'node:path';
import {writeFileAtomically} from '@electron/main/AtomicFile';
const MAX_NICKNAME_LENGTH = 32;
const NUMERIC_ID = /^\d+$/u;

export type LocalNicknameMap = Record<string, string>;

export function requireNumericId(value: unknown, label: string): string {
	if (typeof value !== 'string' || !NUMERIC_ID.test(value)) {
		throw new Error(`${label} must be a numeric Fluxer ID`);
	}
	return value;
}

function normalizeNickname(value: unknown): string {
	if (typeof value !== 'string') {
		throw new Error('Nickname must be a string');
	}
	if (value.length === 0 || value !== value.trim()) {
		throw new Error('Nickname must be a non-empty trimmed string');
	}
	if (Array.from(value).length > MAX_NICKNAME_LENGTH) {
		throw new Error(`Nickname must not exceed ${MAX_NICKNAME_LENGTH} characters`);
	}
	return value;
}

function parseLocalNicknameMap(contents: string): LocalNicknameMap {
	const parsed: unknown = JSON.parse(contents);
	if (parsed === null || typeof parsed !== 'object' || Array.isArray(parsed)) {
		throw new Error('Local nickname config must contain a JSON object');
	}
	const nicknames: LocalNicknameMap = {};
	for (const [userId, nickname] of Object.entries(parsed)) {
		requireNumericId(userId, 'User ID');
		nicknames[userId] = normalizeNickname(nickname);
	}
	return nicknames;
}

function localNicknameFile(configDirectory: string, guildId: string): string {
	return path.join(configDirectory, `nickname_${requireNumericId(guildId, 'Guild ID')}.conf`);
}

export async function readLocalNicknames(configDirectory: string, guildId: string): Promise<LocalNicknameMap> {
	const file = localNicknameFile(configDirectory, guildId);
	try {
		return parseLocalNicknameMap(await fs.readFile(file, 'utf8'));
	} catch (error) {
		if ((error as NodeJS.ErrnoException).code === 'ENOENT') {
			return {};
		}
		throw error;
	}
}

export async function writeLocalNickname(
	configDirectory: string,
	guildId: string,
	userId: string,
	nickname: string | null,
): Promise<LocalNicknameMap> {
	const normalizedGuildId = requireNumericId(guildId, 'Guild ID');
	const normalizedUserId = requireNumericId(userId, 'User ID');
	const normalizedNickname = nickname === null || nickname.trim().length === 0 ? null : normalizeNickname(nickname.trim());
	const nicknames = await readLocalNicknames(configDirectory, normalizedGuildId);
	if (normalizedNickname === null) {
		delete nicknames[normalizedUserId];
	} else {
		nicknames[normalizedUserId] = normalizedNickname;
	}
	await fs.mkdir(configDirectory, {recursive: true, mode: 0o700});
	await writeFileAtomically(
		localNicknameFile(configDirectory, normalizedGuildId),
		`${JSON.stringify(nicknames, null, 2)}\n`,
		0o600,
	);
	return nicknames;
}

