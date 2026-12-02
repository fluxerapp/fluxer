// SPDX-License-Identifier: AGPL-3.0-or-later

import os from 'node:os';
import path from 'node:path';
import {
	readLocalNicknames,
	requireNumericId,
	writeLocalNickname,
} from '@electron/main/LocalNicknameFiles';
import {requirePrivilegedRendererDocumentSender} from '@electron/main/PrivilegedRendererDocuments';
import {ipcMain} from 'electron';

const READ_LOCAL_NICKNAMES_CHANNEL = 'local-nicknames:read';
const WRITE_LOCAL_NICKNAME_CHANNEL = 'local-nicknames:write';

function resolveConfigDirectory(): string {
	const xdgConfigHome = process.env.XDG_CONFIG_HOME?.trim();
	return xdgConfigHome ? path.resolve(xdgConfigHome) : path.join(os.homedir(), '.config');
}

export function registerLocalNicknameIpcHandlers(): void {
	const configDirectory = resolveConfigDirectory();
	ipcMain.handle(READ_LOCAL_NICKNAMES_CHANNEL, (event, guildId: unknown) => {
		requirePrivilegedRendererDocumentSender(event, READ_LOCAL_NICKNAMES_CHANNEL);
		return readLocalNicknames(configDirectory, requireNumericId(guildId, 'Guild ID'));
	});
	ipcMain.handle(
		WRITE_LOCAL_NICKNAME_CHANNEL,
		(event, guildId: unknown, userId: unknown, nickname: unknown) => {
			requirePrivilegedRendererDocumentSender(event, WRITE_LOCAL_NICKNAME_CHANNEL);
			if (nickname !== null && typeof nickname !== 'string') {
				throw new Error('Nickname must be a string or null');
			}
			return writeLocalNickname(
				configDirectory,
				requireNumericId(guildId, 'Guild ID'),
				requireNumericId(userId, 'User ID'),
				nickname,
			);
		},
	);
}

