// SPDX-License-Identifier: AGPL-3.0-or-later

import child_process from 'node:child_process';
import crypto from 'node:crypto';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import {APP_PROTOCOL} from '@electron/common/Constants';
import {
	DESKTOP_APP_NAME,
	LEGACY_LINUX_DESKTOP_ENTRY_ID,
	LINUX_DESKTOP_ENTRY_ID,
	LINUX_ICON_NAME,
	OTHER_CHANNEL_LINUX_DESKTOP_FILES,
} from '@electron/common/DesktopIdentity';
import {createChildLogger} from '@electron/common/Logger';
import {IS_OFFLINE_BUILD} from '@electron/common/OfflineBuild';
import type {LinuxAppMenuEntryState} from '@electron/common/Types';
import {getAppResourcesPath} from '@electron/main/DesktopDistributionPath';
import {
	desktopExecRunsPath,
	isAppImageIntegratorEntry,
	readDesktopEntryValue,
	setDesktopEntryValue,
} from '@electron/main/DesktopEntryText';
import {isDirectMessagesAvailable, onDirectMessagesAvailabilityChange, TASK_ARG_PREFIX} from '@electron/main/JumpList';
import {getStableLinuxLaunchPath} from '@electron/main/LinuxLaunchPath';
import {isFlatpakRuntime} from '@electron/main/LinuxSandbox';
import {getNativeLocale, t} from '@electron/main/MainI18n';
import {app} from 'electron';

const logger = createChildLogger('LinuxDesktopEntry');
const APP_NAME = DESKTOP_APP_NAME;
const APP_ID = LINUX_DESKTOP_ENTRY_ID;
const WM_CLASS = APP_ID;
const DESKTOP_FILE_BASENAME = `${APP_ID}.desktop`;
const LEGACY_DESKTOP_FILE_BASENAME = `${LEGACY_LINUX_DESKTOP_ENTRY_ID}.desktop`;
const GENERIC_NAME_DEFAULT = 'Instant Messenger';
const COMMENT_DEFAULT = 'Instant messaging and VoIP';
export const GENERATED_MARKER = '# X-Generated-By=fluxer-desktop';
const GENERATED_DIGEST_PREFIX = '# X-Generated-Digest=';
const DESKTOP_ACTIONS = [
	{
		id: 'open-settings',
		nameKey: 'desktop.jumpList.openSettings',
	},
	{
		id: 'new-dm',
		nameKey: 'desktop.jumpList.newDirectMessage',
	},
] as const;
const HICOLOR_ICON_SIZES = [16, 24, 32, 48, 64, 128, 256, 512] as const;
const PROTOCOL_REGISTRATION_TIMEOUT_MS = 5000;
const APP_MENU_CHOICE_FILE = 'linux-app-menu-entry-v1';
const SCHEME_HANDLER_MIME_TYPE = `x-scheme-handler/${APP_PROTOCOL}`;

type AppMenuChoice = 'added' | 'declined';

function getXdgDataHome(): string {
	const override = process.env.XDG_DATA_HOME;
	if (override && override.length > 0) return override;
	return path.join(os.homedir(), '.local', 'share');
}

function getXdgDataDirs(): Array<string> {
	const override = process.env.XDG_DATA_DIRS;
	const raw = override && override.length > 0 ? override : '/usr/local/share:/usr/share';
	return raw.split(':').filter((entry) => entry.length > 0);
}

function getXdgConfigHome(): string {
	const override = process.env.XDG_CONFIG_HOME;
	if (override && override.length > 0) return override;
	return path.join(os.homedir(), '.config');
}

function getUserApplicationsDir(): string {
	return path.join(getXdgDataHome(), 'applications');
}

export function getLinuxApplicationsDirs(): Array<string> {
	return [getUserApplicationsDir(), ...getXdgDataDirs().map((dataDir) => path.join(dataDir, 'applications'))];
}

function getDesktopFilePath(): string {
	return path.join(getUserApplicationsDir(), DESKTOP_FILE_BASENAME);
}

function findSystemDesktopEntry(basename = DESKTOP_FILE_BASENAME): string | null {
	for (const dataDir of getXdgDataDirs()) {
		const candidate = path.join(dataDir, 'applications', basename);
		try {
			if (fs.existsSync(candidate)) return candidate;
		} catch {}
	}
	return null;
}

function findThirdPartyDesktopEntry(execPath: string): string | null {
	const applicationsDir = getUserApplicationsDir();
	let entries: Array<string>;
	try {
		entries = fs.readdirSync(applicationsDir);
	} catch {
		return null;
	}
	let firstMatch: string | null = null;
	for (const entry of entries.sort()) {
		if (
			!entry.endsWith('.desktop') ||
			entry === DESKTOP_FILE_BASENAME ||
			OTHER_CHANNEL_LINUX_DESKTOP_FILES.has(entry)
		) {
			continue;
		}
		const candidate = path.join(applicationsDir, entry);
		const contents = readExistingDesktopFile(candidate);
		if (contents === null || contents.includes(GENERATED_MARKER)) continue;
		if (!desktopExecRunsPath(readDesktopEntryValue(contents, 'Exec'), execPath)) continue;
		if (isAppImageIntegratorEntry(contents, execPath)) return candidate;
		firstMatch ??= candidate;
	}
	return firstMatch;
}

export function escapeDesktopValue(value: string): string {
	return value.replace(/\\/g, '\\\\').replace(/\n/g, '\\n').replace(/\t/g, '\\t').replace(/\r/g, '\\r');
}

export function quoteExecArg(value: string): string {
	return `"${value.replace(/(["`$\\])/g, '\\$1')}"`;
}

function getHicolorIconPaths(size: (typeof HICOLOR_ICON_SIZES)[number]): {source: string; target: string} {
	return {
		source: path.join(getAppResourcesPath(), 'icons', `${size}x${size}.png`),
		target: path.join(getXdgDataHome(), 'icons', 'hicolor', `${size}x${size}`, 'apps', `${LINUX_ICON_NAME}.png`),
	};
}

function installHicolorIcons(): void {
	for (const size of HICOLOR_ICON_SIZES) {
		const {source, target} = getHicolorIconPaths(size);
		try {
			if (!fs.existsSync(source)) continue;
			fs.mkdirSync(path.dirname(target), {recursive: true});
			fs.copyFileSync(source, target);
		} catch (error) {
			logger.debug('Failed to install Linux hicolor icon', {source, target, error});
		}
	}
}

function removeHicolorIcons(): void {
	for (const size of HICOLOR_ICON_SIZES) {
		const {source, target} = getHicolorIconPaths(size);
		try {
			if (!fs.lstatSync(target).isFile() || !fs.readFileSync(target).equals(fs.readFileSync(source))) continue;
			fs.unlinkSync(target);
		} catch (error) {
			logger.debug('Left a Linux hicolor icon in place', {target, error});
		}
	}
}

function buildDesktopActionExecLine(execPath: string, taskId: (typeof DESKTOP_ACTIONS)[number]['id']): string {
	return `${quoteExecArg(execPath)} ${TASK_ARG_PREFIX}${taskId} %U`;
}

function buildDesktopActionEntries(execPath: string): Array<string> {
	const actions = DESKTOP_ACTIONS.filter((action) => action.id !== 'new-dm' || isDirectMessagesAvailable());
	const entries = [`Actions=${actions.map((action) => action.id).join(';')};`];
	for (const action of actions) {
		entries.push(
			'',
			`[Desktop Action ${action.id}]`,
			`Name=${escapeDesktopValue(t(action.nameKey))}`,
			`Exec=${escapeDesktopValue(buildDesktopActionExecLine(execPath, action.id))}`,
		);
	}
	return entries;
}

function buildLocalizedEntryLines(key: string, defaultValue: string, localizedValue: string): Array<string> {
	const lines = [`${key}=${escapeDesktopValue(defaultValue)}`];
	if (localizedValue !== defaultValue) {
		const entryLocale = getNativeLocale().replace(/-/g, '_');
		lines.push(`${key}[${entryLocale}]=${escapeDesktopValue(localizedValue)}`);
	}
	return lines;
}

function buildDesktopFileBody(execPath: string, hidden: boolean): string {
	const execLine = `${quoteExecArg(execPath)} %U`;
	return [
		'[Desktop Entry]',
		GENERATED_MARKER,
		'Type=Application',
		'Version=1.5',
		`Name=${escapeDesktopValue(APP_NAME)}`,
		...buildLocalizedEntryLines('GenericName', GENERIC_NAME_DEFAULT, t('desktop.linuxEntry.genericName')),
		...buildLocalizedEntryLines('Comment', COMMENT_DEFAULT, t('desktop.linuxEntry.comment')),
		`Exec=${escapeDesktopValue(execLine)}`,
		`TryExec=${escapeDesktopValue(execPath)}`,
		`Icon=${escapeDesktopValue(LINUX_ICON_NAME)}`,
		'Terminal=false',
		'Categories=Network;InstantMessaging;Chat;',
		`MimeType=x-scheme-handler/${APP_PROTOCOL};`,
		...(hidden ? [] : [`StartupWMClass=${WM_CLASS}`]),
		'SingleMainWindow=true',
		'StartupNotify=true',
		...(hidden ? ['NoDisplay=true'] : []),
		...buildDesktopActionEntries(execPath),
		'',
	].join('\n');
}

function digestDesktopFileBody(body: string): string {
	return crypto.createHash('sha256').update(body, 'utf8').digest('hex');
}

function buildDesktopFileContents(execPath: string, hidden: boolean): string {
	const body = buildDesktopFileBody(execPath, hidden);
	return body.replace(
		`${GENERATED_MARKER}\n`,
		`${GENERATED_MARKER}\n${GENERATED_DIGEST_PREFIX}${digestDesktopFileBody(body)}\n`,
	);
}

function isExecutableFile(candidate: string): boolean {
	try {
		if (!fs.statSync(candidate).isFile()) return false;
		fs.accessSync(candidate, fs.constants.X_OK);
		return true;
	} catch {
		return false;
	}
}

function isStaleDesktopFile(contents: string): boolean {
	const tryExec = readDesktopEntryValue(contents, 'TryExec');
	if (tryExec === null || !tryExec.startsWith('/')) return false;
	return !isExecutableFile(tryExec);
}

function isUnmodifiedGeneratedFile(contents: string, execPath: string): boolean {
	if (!contents.includes(GENERATED_MARKER)) return false;
	const lines = contents.split('\n');
	const digestIndex = lines.findIndex((line) => line.startsWith(GENERATED_DIGEST_PREFIX));
	if (digestIndex === -1) {
		return contents === buildDesktopFileBody(execPath, false) || contents === buildDesktopFileBody(execPath, true);
	}
	const digest = lines[digestIndex].slice(GENERATED_DIGEST_PREFIX.length).trim();
	const body = lines.filter((_, index) => index !== digestIndex).join('\n');
	return digestDesktopFileBody(body) === digest;
}

function readExistingDesktopFile(filePath: string): string | null {
	try {
		return fs.readFileSync(filePath, 'utf8');
	} catch {
		return null;
	}
}

function runUpdateDesktopDatabase(applicationsDir: string): void {
	child_process.execFile('update-desktop-database', [applicationsDir], {timeout: 5000}, (error) => {
		if (error) {
			logger.debug('update-desktop-database returned non-zero or was not found', {
				message: error.message,
			});
		}
	});
}

function isDefaultProtocolClient(): boolean {
	try {
		return app.isDefaultProtocolClient(APP_PROTOCOL);
	} catch (error) {
		logger.debug('Failed to read the protocol client registration', {error});
		return false;
	}
}

function registerProtocolClientInProcess(): void {
	try {
		app.setAsDefaultProtocolClient(APP_PROTOCOL);
	} catch (error) {
		logger.warn('Failed to register protocol client', {error});
	}
}

function registerProtocolClient(): void {
	if (isDefaultProtocolClient()) return;
	const desktopName = process.env.CHROME_DESKTOP;
	if (!desktopName) {
		logger.debug('Skipping protocol client registration because the desktop name is not set');
		return;
	}
	child_process.execFile(
		'xdg-mime',
		['default', desktopName, `x-scheme-handler/${APP_PROTOCOL}`],
		{timeout: PROTOCOL_REGISTRATION_TIMEOUT_MS},
		(error) => {
			if (!error) return;
			logger.debug('xdg-mime could not register the protocol client, registering in process', {
				message: error.message,
			});
			registerProtocolClientInProcess();
		},
	);
}

function removeOwnSchemeHandler(contents: string): string {
	const ownIds = new Set([DESKTOP_FILE_BASENAME, LEGACY_DESKTOP_FILE_BASENAME]);
	const lines: Array<string> = [];
	for (const line of contents.split('\n')) {
		const separator = line.indexOf('=');
		if (separator <= 0 || line.slice(0, separator).trim() !== SCHEME_HANDLER_MIME_TYPE) {
			lines.push(line);
			continue;
		}
		const handlers = line
			.slice(separator + 1)
			.split(';')
			.map((handler) => handler.trim())
			.filter((handler) => handler.length > 0);
		const remaining = handlers.filter((handler) => !ownIds.has(handler));
		if (remaining.length === handlers.length) {
			lines.push(line);
		} else if (remaining.length > 0) {
			lines.push(`${SCHEME_HANDLER_MIME_TYPE}=${remaining.join(';')};`);
		}
	}
	return lines.join('\n');
}

function unregisterProtocolClient(): void {
	const filePath = path.join(getXdgConfigHome(), 'mimeapps.list');
	const contents = readExistingDesktopFile(filePath);
	if (contents === null) return;
	const updated = removeOwnSchemeHandler(contents);
	if (updated === contents) return;
	try {
		const stat = fs.lstatSync(filePath);
		if (!stat.isFile()) return;
		writeDesktopFileAtomically(filePath, updated, stat.mode & 0o777);
		logger.info('Removed our fluxer:// handler from mimeapps.list', {filePath});
	} catch (error) {
		logger.warn('Failed to remove our fluxer:// handler from mimeapps.list', {filePath, error});
	}
}

function removeFile(filePath: string, reason: string): boolean {
	try {
		fs.unlinkSync(filePath);
		logger.info(reason, {filePath});
		return true;
	} catch (error) {
		logger.warn('Failed to remove .desktop entry', {filePath, error});
		return false;
	}
}

function removeLegacyGeneratedDesktopEntry(): boolean {
	const legacyPath = path.join(getUserApplicationsDir(), LEGACY_DESKTOP_FILE_BASENAME);
	const contents = readExistingDesktopFile(legacyPath);
	if (contents === null || !contents.includes(GENERATED_MARKER)) return false;
	return removeFile(legacyPath, 'Removed the generated .desktop entry for the previous desktop id');
}

function writeDesktopFileAtomically(filePath: string, contents: string, mode = 0o644): void {
	const tempPath = `${filePath}.${crypto.randomBytes(8).toString('hex')}.tmp`;
	try {
		fs.mkdirSync(path.dirname(filePath), {recursive: true});
		fs.writeFileSync(tempPath, contents, {encoding: 'utf8', mode, flag: 'wx'});
		fs.chmodSync(tempPath, mode);
		fs.renameSync(tempPath, filePath);
	} catch (error) {
		try {
			fs.rmSync(tempPath, {force: true});
		} catch {}
		throw error;
	}
}

function claimThirdPartyWindowClass(filePath: string, execPath: string): boolean {
	if (path.dirname(filePath) !== getUserApplicationsDir()) return false;
	const contents = readExistingDesktopFile(filePath);
	if (contents === null || !isAppImageIntegratorEntry(contents, execPath)) return false;
	if (readDesktopEntryValue(contents, 'StartupWMClass') === WM_CLASS) return false;
	const updated = setDesktopEntryValue(contents, 'StartupWMClass', WM_CLASS);
	if (updated === contents) return false;
	try {
		const stat = fs.lstatSync(filePath);
		if (!stat.isFile()) return false;
		writeDesktopFileAtomically(filePath, updated, stat.mode & 0o777);
		logger.info('Set our window class on the integrator .desktop entry so the window groups with it', {filePath});
		return true;
	} catch (error) {
		logger.warn('Failed to set the window class on the integrator .desktop entry', {filePath, error});
		return false;
	}
}

function syncUserDesktopEntry(allowWrite: boolean): boolean {
	const execPath = getStableLinuxLaunchPath();
	const filePath = getDesktopFilePath();
	const existing = readExistingDesktopFile(filePath);
	const systemEntry = findSystemDesktopEntry();
	const owned = existing !== null && (isUnmodifiedGeneratedFile(existing, execPath) || isStaleDesktopFile(existing));
	if (systemEntry) {
		if (owned) {
			return removeFile(filePath, 'Removed a user .desktop entry shadowing the system entry');
		}
		logger.debug('System-wide .desktop entry detected; skipping user-local copy', {systemEntry});
		return false;
	}
	if (!allowWrite) {
		logger.debug('Skipping the Linux .desktop entry because the user has not added it to the app menu');
		return false;
	}
	if (existing !== null && !owned) {
		logger.debug('Linux .desktop entry was hand-edited; leaving untouched', {filePath});
		return false;
	}
	installHicolorIcons();
	const thirdPartyEntry = findThirdPartyDesktopEntry(execPath) ?? findSystemDesktopEntry(LEGACY_DESKTOP_FILE_BASENAME);
	if (thirdPartyEntry) {
		logger.debug('Another .desktop entry manages the app menu entry; keeping ours hidden', {thirdPartyEntry});
	}
	const claimed = thirdPartyEntry !== null && claimThirdPartyWindowClass(thirdPartyEntry, execPath);
	const desired = buildDesktopFileContents(execPath, thirdPartyEntry !== null);
	if (existing === desired) {
		logger.debug('Linux .desktop entry already up to date', {filePath});
		return claimed;
	}
	writeDesktopFileAtomically(filePath, desired);
	logger.info('Wrote Linux .desktop entry', {filePath, execPath});
	return true;
}

function refreshDesktopEntryActions(): void {
	try {
		if (syncUserDesktopEntry(isAppMenuEntryAllowed())) runUpdateDesktopDatabase(getUserApplicationsDir());
	} catch (error) {
		logger.warn('Failed to rewrite the Linux .desktop entry actions', {filePath: getDesktopFilePath(), error});
	}
}

let actionRefreshSubscribed = false;

function desktopEntryResolves(): boolean {
	return findSystemDesktopEntry() !== null || readExistingDesktopFile(getDesktopFilePath()) !== null;
}

function getAppMenuChoicePath(): string {
	return path.join(app.getPath('userData'), APP_MENU_CHOICE_FILE);
}

function readAppMenuChoice(): AppMenuChoice | null {
	try {
		const value = fs.readFileSync(getAppMenuChoicePath(), 'utf8').trim();
		return value === 'added' || value === 'declined' ? value : null;
	} catch {
		return null;
	}
}

function writeAppMenuChoice(choice: AppMenuChoice): void {
	try {
		fs.mkdirSync(path.dirname(getAppMenuChoicePath()), {recursive: true});
		fs.writeFileSync(getAppMenuChoicePath(), choice, 'utf8');
	} catch (error) {
		logger.warn('Failed to save the app menu entry choice', {error});
	}
}

function hasGeneratedUserDesktopEntry(): boolean {
	return [getDesktopFilePath(), path.join(getUserApplicationsDir(), LEGACY_DESKTOP_FILE_BASENAME)].some(
		(filePath) => readExistingDesktopFile(filePath)?.includes(GENERATED_MARKER) === true,
	);
}

function isAppMenuEntryAllowed(): boolean {
	const choice = readAppMenuChoice();
	if (choice !== null) return choice === 'added';
	return hasGeneratedUserDesktopEntry();
}

function managesOwnDesktopEntry(): boolean {
	return (
		process.platform === 'linux' &&
		app.isPackaged &&
		!isFlatpakRuntime() &&
		!IS_OFFLINE_BUILD &&
		process.env.FLUXER_DISABLE_DESKTOP_FILE !== '1' &&
		findSystemDesktopEntry() === null
	);
}

function applyUserDesktopEntry(changed: boolean, allowWrite: boolean): void {
	try {
		changed = syncUserDesktopEntry(allowWrite) || changed;
	} catch (error) {
		logger.warn('Failed to write Linux .desktop entry; deep links and portals may not resolve the app', {
			filePath: getDesktopFilePath(),
			error,
		});
	}
	if (changed) runUpdateDesktopDatabase(getUserApplicationsDir());
	if (!actionRefreshSubscribed) {
		actionRefreshSubscribed = true;
		onDirectMessagesAvailabilityChange(refreshDesktopEntryActions);
	}
	if (desktopEntryResolves()) registerProtocolClient();
}

function removeUserDesktopEntry(): void {
	const filePath = getDesktopFilePath();
	let changed = removeLegacyGeneratedDesktopEntry();
	if (readExistingDesktopFile(filePath)?.includes(GENERATED_MARKER) === true) {
		changed = removeFile(filePath, 'Removed the Linux .desktop entry') || changed;
	}
	removeHicolorIcons();
	unregisterProtocolClient();
	if (changed) runUpdateDesktopDatabase(getUserApplicationsDir());
}

export function getLinuxAppMenuEntryState(): LinuxAppMenuEntryState {
	if (!managesOwnDesktopEntry()) return {available: false, enabled: false, prompt: false};
	const enabled = isAppMenuEntryAllowed();
	const prompt =
		!enabled && readAppMenuChoice() === null && findThirdPartyDesktopEntry(getStableLinuxLaunchPath()) === null;
	return {available: true, enabled, prompt};
}

export function setLinuxAppMenuEntryEnabled(enabled: boolean): LinuxAppMenuEntryState {
	if (!managesOwnDesktopEntry()) return getLinuxAppMenuEntryState();
	writeAppMenuChoice(enabled ? 'added' : 'declined');
	if (enabled) {
		applyUserDesktopEntry(removeLegacyGeneratedDesktopEntry(), true);
	} else {
		removeUserDesktopEntry();
	}
	return getLinuxAppMenuEntryState();
}

export function dismissLinuxAppMenuEntryPrompt(): void {
	if (managesOwnDesktopEntry() && readAppMenuChoice() === null) writeAppMenuChoice('declined');
}

export function ensureLinuxDesktopEntry(): void {
	if (process.platform !== 'linux') return;
	if (!app.isPackaged) {
		logger.debug('Skipping .desktop entry management for an unpackaged run');
		return;
	}
	if (isFlatpakRuntime()) {
		logger.debug('Skipping .desktop entry creation in Flatpak; package export owns launcher/protocol integration');
		registerProtocolClient();
		return;
	}
	if (IS_OFFLINE_BUILD || process.env.FLUXER_DISABLE_DESKTOP_FILE === '1') {
		logger.debug('Skipping .desktop entry management; the package installs its own entry');
		if (findSystemDesktopEntry() !== null) registerProtocolClient();
		return;
	}
	const allowWrite = isAppMenuEntryAllowed();
	applyUserDesktopEntry(removeLegacyGeneratedDesktopEntry(), allowWrite);
}
