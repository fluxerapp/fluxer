// SPDX-License-Identifier: AGPL-3.0-or-later

import {execFile} from 'node:child_process';
import fs from 'node:fs';
import path from 'node:path';
import {promisify} from 'node:util';
import {createChildLogger} from '@electron/common/Logger';
import {IS_OFFLINE_BUILD} from '@electron/common/OfflineBuild';
import {findKnownGame} from '@electron/main/ModActivityGames';
import {
	parseRegistryValue,
	parseSteamAppName,
	parseSteamLibraries,
	parseTasklist,
} from '@electron/main/ModActivityParsers';
import {requirePrivilegedRendererDocumentSender} from '@electron/main/PrivilegedRendererDocuments';
import {MOD_ACTIVITY_CHANNELS, type ModActivityProgram} from '@fluxer/desktop_ipc/src/ModActivityContract';
import {isObjectLike as isRecord} from '@fluxer/record_utils/src/RecordGuards';
import {ipcMain} from 'electron';

const logger = createChildLogger('ModActivity');
const run = promisify(execFile);
const COMMAND_OPTIONS = {windowsHide: true, maxBuffer: 4 * 1024 * 1024, timeout: 10_000};
const STEAM_KEY = 'HKCU\\Software\\Valve\\Steam';
/** Steam lists these as running games, but nobody is playing them. */
const NOT_GAMES: ReadonlySet<string> = new Set(['0', '431960', '250820', '228980']);
const MAX_PROGRAMS = 100;
const steamNames = new Map<string, string | null>();

async function queryRegistry(key: string, value: string): Promise<string | null> {
	try {
		const {stdout} = await run('reg.exe', ['query', key, '/v', value], COMMAND_OPTIONS);
		return parseRegistryValue(stdout, value);
	} catch {
		return null;
	}
}

async function readText(file: string): Promise<string | null> {
	try {
		return await fs.promises.readFile(file, 'utf8');
	} catch {
		return null;
	}
}

async function findSteamAppName(appId: string): Promise<string | null> {
	const steamPath = await queryRegistry(STEAM_KEY, 'SteamPath');
	if (steamPath !== null) {
		const listed = parseSteamLibraries((await readText(path.join(steamPath, 'steamapps', 'libraryfolders.vdf'))) ?? '');
		for (const library of new Set([steamPath, ...listed])) {
			const manifest = await readText(path.join(library, 'steamapps', `appmanifest_${appId}.acf`));
			const name = manifest === null ? null : parseSteamAppName(manifest);
			if (name !== null) return name;
		}
	}
	return await queryRegistry(`${STEAM_KEY}\\Apps\\${appId}`, 'Name');
}

async function findSteamGame(): Promise<string | null> {
	if (process.platform !== 'win32') return null;
	const appId = await queryRegistry(STEAM_KEY, 'RunningAppID');
	if (appId === null || !/^\d+$/u.test(appId) || NOT_GAMES.has(appId)) return null;
	const known = steamNames.get(appId);
	if (known !== undefined) return known;
	const name = await findSteamAppName(appId);
	steamNames.set(appId, name);
	return name;
}

async function listProcesses(): Promise<Array<string>> {
	try {
		if (process.platform === 'win32') {
			return parseTasklist((await run('tasklist.exe', ['/fo', 'csv', '/nh'], COMMAND_OPTIONS)).stdout);
		}
		const {stdout} = await run('ps', ['-eo', 'comm='], COMMAND_OPTIONS);
		return stdout
			.split('\n')
			.map((line) => path.basename(line.trim()))
			.filter(Boolean);
	} catch (error) {
		logger.warn('Failed to list running programs', error);
		return [];
	}
}

/** The programs with a window, which is what someone would recognize when picking a game. */
async function listPrograms(): Promise<Array<string>> {
	if (process.platform !== 'win32') return [...new Set(await listProcesses())].sort();
	const script =
		'[Console]::OutputEncoding=[Text.Encoding]::UTF8; Get-Process | Where-Object {$_.MainWindowTitle} | ForEach-Object {$_.ProcessName + ".exe"}';
	try {
		const {stdout} = await run(
			'powershell.exe',
			['-NoProfile', '-NonInteractive', '-Command', script],
			COMMAND_OPTIONS,
		);
		const names = stdout.split(/\r?\n/u).map((line) => line.trim());
		return [...new Set(names.filter(Boolean))].sort((a, b) => a.localeCompare(b));
	} catch (error) {
		logger.warn('Failed to list open programs', error);
		return [...new Set(await listProcesses())].sort((a, b) => a.localeCompare(b));
	}
}

function readPrograms(value: unknown): Array<ModActivityProgram> {
	if (!Array.isArray(value)) return [];
	return value.slice(0, MAX_PROGRAMS).flatMap((entry: unknown) => {
		if (!isRecord(entry) || typeof entry.process !== 'string' || typeof entry.name !== 'string') return [];
		return [{process: entry.process.toLowerCase(), name: entry.name.slice(0, 100)}];
	});
}

async function findGame(programs: ReadonlyArray<ModActivityProgram>): Promise<string | null> {
	const running = new Set((await listProcesses()).map((name) => name.toLowerCase()));
	const added = programs.find((program) => running.has(program.process));
	return added?.name ?? (await findSteamGame()) ?? findKnownGame(running);
}

export function registerModActivityHandlers(): void {
	if (!IS_OFFLINE_BUILD) return;
	ipcMain.handle(MOD_ACTIVITY_CHANNELS.findGame, (event, programs: unknown) => {
		requirePrivilegedRendererDocumentSender(event, MOD_ACTIVITY_CHANNELS.findGame);
		return findGame(readPrograms(programs));
	});
	ipcMain.handle(MOD_ACTIVITY_CHANNELS.listPrograms, (event) => {
		requirePrivilegedRendererDocumentSender(event, MOD_ACTIVITY_CHANNELS.listPrograms);
		return listPrograms();
	});
}
