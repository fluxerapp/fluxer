// SPDX-License-Identifier: AGPL-3.0-or-later

import fs from 'node:fs';
import path from 'node:path';
import {DESKTOP_APP_NAME} from '@electron/common/DesktopIdentity';
import {createChildLogger} from '@electron/common/Logger';
import {app} from 'electron';

const logger = createChildLogger('MainI18n');
const FALLBACK_STRINGS: Readonly<Record<string, string>> = Object.freeze({
	'desktop.appMenu.about': 'About {appName}',
	'desktop.appMenu.preferences': 'Preferences...',
	'desktop.appMenu.preferencesPlain': 'Preferences',
	'desktop.appMenu.hide': 'Hide {appName}',
	'desktop.appMenu.hideOthers': 'Hide others',
	'desktop.appMenu.showAll': 'Show all',
	'desktop.appMenu.services': 'Services',
	'desktop.appMenu.quit': 'Quit {appName}',
	'desktop.appMenu.exit': 'Exit',
	'desktop.appMenu.file': 'File',
	'desktop.appMenu.edit': 'Edit',
	'desktop.appMenu.undo': 'Undo',
	'desktop.appMenu.redo': 'Redo',
	'desktop.appMenu.cut': 'Cut',
	'desktop.appMenu.copy': 'Copy',
	'desktop.appMenu.paste': 'Paste',
	'desktop.appMenu.pasteAndMatchStyle': 'Paste and match style',
	'desktop.appMenu.delete': 'Delete',
	'desktop.appMenu.selectAll': 'Select all',
	'desktop.appMenu.speech': 'Speech',
	'desktop.appMenu.startSpeaking': 'Start speaking',
	'desktop.appMenu.stopSpeaking': 'Stop speaking',
	'desktop.appMenu.view': 'View',
	'desktop.appMenu.reload': 'Reload',
	'desktop.appMenu.forceReload': 'Force reload',
	'desktop.appMenu.toggleDeveloperTools': 'Toggle developer tools',
	'desktop.appMenu.actualSize': 'Actual size',
	'desktop.appMenu.zoomIn': 'Zoom in',
	'desktop.appMenu.zoomOut': 'Zoom out',
	'desktop.appMenu.toggleFullScreen': 'Toggle full screen',
	'desktop.appMenu.window': 'Window',
	'desktop.appMenu.minimize': 'Minimize',
	'desktop.appMenu.zoomWindow': 'Zoom',
	'desktop.appMenu.close': 'Close',
	'desktop.appMenu.closeTab': 'Close tab',
	'desktop.appMenu.closeWindow': 'Close window',
	'desktop.appMenu.bringAllToFront': 'Bring all to front',
	'desktop.appMenu.help': 'Help',
	'desktop.appMenu.website': 'Website',
	'desktop.appMenu.github': 'GitHub',
	'desktop.appMenu.reportIssue': 'Report issue',
	'desktop.appMenu.troubleshooting': 'Troubleshooting',
	'desktop.troubleshooting.disableHardwareAccelerationAndRestart': 'Disable hardware acceleration and restart',
	'desktop.troubleshooting.enableHardwareAccelerationAndRestart': 'Enable hardware acceleration and restart',
	'desktop.troubleshooting.reload': 'Reload',
	'desktop.troubleshooting.resetAppDataAndRestart': 'Reset app data and restart',
	'desktop.troubleshooting.resetTitle': 'Reset app data',
	'desktop.troubleshooting.resetMessage': "Are you sure you want to reset {appName}'s app data?",
	'desktop.troubleshooting.resetDetail':
		'This will sign you out, clear cached files and stored sessions, and restart the desktop app. Your account, communities, and messages in {appName} are not affected.',
	'desktop.troubleshooting.resetConfirm': 'Reset and restart',
	'desktop.troubleshooting.resetCancel': 'Cancel',
	'desktop.tray.show': 'Show {appName}',
	'desktop.tray.hide': 'Hide {appName}',
	'desktop.tray.openSettings': 'Open settings',
	'desktop.tray.status': 'Status',
	'desktop.tray.statusOnline': 'Online',
	'desktop.tray.statusIdle': 'Idle',
	'desktop.tray.statusDnd': 'Do not disturb',
	'desktop.tray.statusInvisible': 'Invisible',
	'desktop.tray.muteMic': 'Mute microphone',
	'desktop.tray.unmuteMic': 'Unmute microphone',
	'desktop.tray.deafen': 'Deafen',
	'desktop.tray.undeafen': 'Undeafen',
	'desktop.tray.disconnectFrom': 'Disconnect from {channel}',
	'desktop.tray.disconnectVoice': 'Disconnect from voice',
	'desktop.tray.checkForUpdates': 'Check for updates',
	'desktop.tray.reloadToUpdate': 'Reload {appName} to update',
	'desktop.tray.restartToUpdate': 'Restart {appName} to update',
	'desktop.appMenu.checkForUpdates': 'Check for updates...',
	'desktop.update.availableMessage': 'An update for {appName} is ready to install.',
	'desktop.update.availableDetail': '{appName} will restart to finish updating.',
	'desktop.update.reloadDetail': '{appName} will reload to finish updating.',
	'desktop.update.install': 'Update now',
	'desktop.update.later': 'Later',
	'desktop.update.ok': 'OK',
	'desktop.update.download': 'Download',
	'desktop.update.manualMessage': '{appName} {version} is available.',
	'desktop.update.manualDetail': 'Download the new version to update {appName}.',
	'desktop.update.packageManagerMessage':
		'This install is managed by your system. Update {productName} from your software center or package manager.',
	'desktop.update.upToDateMessage': '{appName} is up to date.',
	'desktop.update.upToDateDetail': 'You have version {version}.',
	'desktop.update.checkFailedMessage': "{appName} couldn't check for updates.",
	'desktop.update.checkFailedDetail': 'Check your internet connection and try again.',
	'desktop.update.failedMessage': "{appName} couldn't finish updating.",
	'desktop.update.failedDetail': 'The update did not download or install. Try again or download it yourself.',
	'desktop.update.stillDownloadingDetail': 'The update is still downloading. Try again in a few minutes.',
	'desktop.tray.copyBuildInfo': 'Copy build info',
	'desktop.tray.turnOffCustomCss': 'Turn off custom CSS',
	'desktop.tray.turnOnCustomCss': 'Turn on custom CSS',
	'desktop.tray.restart': 'Restart {appName}',
	'desktop.tray.quit': 'Quit {appName}',
	'desktop.autostart.portalReason': 'Start {appName} automatically when you sign in.',
	'desktop.jumpList.openSettings': 'Open settings',
	'desktop.jumpList.openSettingsDescription': 'Open {appName} settings',
	'desktop.jumpList.newDirectMessage': 'New direct message',
	'desktop.jumpList.newDirectMessageDescription': 'Compose a new direct message',
	'desktop.jumpList.chooseAccount': 'Choose an account',
	'desktop.jumpList.chooseAccountDescription': 'Switch to another signed-in account',
	'desktop.tray.toolTipWithUnread': '{appName} - {description}',
	'desktop.tray.accounts': 'Accounts',
	'desktop.tray.chooseAccount': 'Choose an account…',
	'desktop.tray.accountWithHost': '{name} ({host})',
	'desktop.tray.accountWithMentions': '{label} · {count}',
	'desktop.tray.accountNumbered': 'Account {number}',
	'desktop.notifications.open': 'Open',
	'desktop.themes.addLocalFiles': 'Add local files',
	'desktop.themes.importFolder': 'Import folder',
	'desktop.themes.importCss': 'Import CSS',
	'desktop.themes.linkFile': 'Link file',
	'desktop.themes.cssFilesFilter': 'CSS files',
	'desktop.badge.unreadMessages': 'Unread messages',
	'desktop.badge.unreadMessagesCount': 'Unread messages: {count}',
	'desktop.startup.failedTitle': '{appName} failed to start',
	'desktop.appLoad.failedTitle': "Can't connect",
	'desktop.appLoad.failedMessage': "{appName} can't connect to its servers. It will keep trying in the background.",
	'desktop.appLoad.retry': 'Try again',
	'desktop.appStore.unreadableTitle': '{appName} cannot open its local data',
	'desktop.appStore.unreadableMessage': '{appName} cannot open the local data it saved on this computer.',
	'desktop.appStore.unreadableUnchanged': 'Your accounts and settings have not been changed or deleted.',
	'desktop.appStore.unreadableAdvice': 'Quit {appName}, make sure no other copy is running, and open it again.',
	'desktop.appStore.unreadableDetails': 'Details: {reason}',
	'desktop.appStore.showStoreFolder': 'Show store folder',
	'desktop.localApp.rendererUnavailable': '{appName} could not load its app files. Quit and open it again.',
	'desktop.localApp.rendererFileUnavailable': '{appName} could not read one of its app files. Quit and open it again.',
	'desktop.localApp.notFound': 'Not found',
	'desktop.localApp.apiUnavailable': 'No server is selected for this request.',
	'desktop.linuxEntry.genericName': 'Instant Messenger',
	'desktop.linuxEntry.comment': 'Instant messaging and VoIP',
	'desktop.quickCss.windowTitle': '{appName} | Quick CSS',
	'desktop.saveDialog.allFiles': 'All files',
	'desktop.saveDialog.fileType': '{extension} file',
	'desktop.splash.windowTitle': '{appName} Updater',
	'desktop.splash.checkingForUpdates': 'Checking for updates…',
	'desktop.splash.downloadingUpdates': 'Downloading update {current} of {total}…',
	'desktop.splash.installingUpdates': 'Installing update {current} of {total}…',
	'desktop.splash.verifying': 'Verifying files…',
	'desktop.splash.downloadStalled': 'Download stalled. Retrying in {seconds} sec…',
	'desktop.splash.updateFailed': 'Update failed. Retrying in {seconds} sec…',
	'desktop.splash.shellUpdateDownloading': 'Updating {appName}…',
	'desktop.splash.shellUpdateRestarting': 'Restarting to finish the update…',
	'desktop.splash.blockedUpdateRequired': 'Update required to continue',
	'desktop.splash.blockedUpdateUnreachable': "Can't reach the {appName} update server",
	'desktop.splash.blockedShellUpdate': 'A new version of {appName} is required',
	'desktop.splash.blockedUnsupportedBuild': 'This installation is incomplete. Reinstall {appName}',
	'desktop.splash.launching': 'Starting…',
	'desktop.splash.unreachableLaunch': 'Starting offline…',
	'desktop.splash.waitingLocalNetwork': 'Waiting for local network permission…',
	'desktop.splash.downloadAmount': '{received} of {total} MB',
	'desktop.splash.downloadAmountWithSpeed': '{received} of {total} MB, {speed}',
	'desktop.splash.speedMegabytes': '{value} MB/s',
	'desktop.splash.speedKilobytes': '{value} KB/s',
	'desktop.splash.openLogs': 'Open logs',
	'desktop.splash.copyDiagnostics': 'Copy diagnostics',
	'desktop.splash.copied': 'Copied',
	'desktop.splash.retryNow': 'Retry now',
	'desktop.splash.downloadUpdate': 'Download update',
	'desktop.splash.quit': 'Quit',
	'desktop.splash.updateServerUnreachable':
		"{appName} couldn't reach its update server to download app files. Check your internet connection, proxy or firewall. {appName} keeps retrying.",
	'desktop.splash.notEnoughDiskSpace': 'Not enough disk space to install the update',
	'desktop.tabs.accounts': 'Accounts',
	'desktop.tabs.addAccount': 'Add an account',
	'desktop.tabs.signIn': 'Sign in',
	'desktop.tabs.notLoaded': 'Not loaded',
	'desktop.tabs.inCallFor': 'In a call for {duration}',
	'desktop.tabs.usernameOnHost': '{username} on {host}',
	'desktop.tabs.accessibleName': '{displayName} on {host}',
	'desktop.tabs.mentions': 'Mentions: {count}',
	'desktop.tabs.unread': 'Unread messages',
	'desktop.tabs.inCall': 'In a call',
	'desktop.tabs.crashed': 'Stopped working',
	'desktop.tabs.menu.open': 'Open',
	'desktop.tabs.menu.markAllRead': 'Mark all as read',
	'desktop.tabs.menu.moveUp': 'Move up',
	'desktop.tabs.menu.moveDown': 'Move down',
	'desktop.tabs.menu.unload': 'Unload',
	'desktop.tabs.menu.signOut': 'Sign out',
	'desktop.tabs.menu.hideRail': 'Hide account bar',
	'desktop.tabs.menu.showRail': 'Show account bar',
	'desktop.tabs.cancel': 'Cancel',
	'desktop.tabs.notNow': 'Not now',
	'desktop.tabs.cancelSignIn': 'Cancel sign-in',
	'desktop.tabs.signOutTitle': 'Sign out of {username} on {host}?',
	'desktop.tabs.leaveCallTitle': 'Leave the call?',
	'desktop.tabs.leaveCallBody': '{username} is in a call in {channel}.',
	'desktop.tabs.leaveCallBodyNoChannel': '{username} is in a call.',
	'desktop.tabs.leaveCall': 'Leave call',
	'desktop.tabs.switchCallsTitle': 'Switch calls?',
	'desktop.tabs.switchCallsBody':
		"You're in a call in {channel} as {username} on {host}. Joining this one will leave that call.",
	'desktop.tabs.switchCallsBodyNoChannel':
		"You're in a call as {username} on {host}. Joining this one will leave that call.",
	'desktop.tabs.switchCall': 'Switch call',
	'desktop.tabs.windowMinimize': 'Minimize window',
	'desktop.tabs.windowMaximize': 'Maximize window',
	'desktop.tabs.windowRestore': 'Restore window',
	'desktop.tabs.windowClose': 'Close window',
	'desktop.tabs.crashTitle': 'This account stopped working',
	'desktop.tabs.crashBody': 'Your other accounts are fine.',
	'desktop.tabs.crashReload': 'Reload',
	'desktop.tabs.updateWithCallTitle': 'Restart to update?',
	'desktop.tabs.updateWithCallBody': 'Your call will end.',
	'desktop.tabs.updateRestart': 'Restart',
	'desktop.tabs.updateLater': 'Later',
	'desktop.tabs.restartTitle': 'Restart Fluxer?',
	'desktop.tabs.turnOffBody': 'Fluxer needs to restart to apply this change.',
	'desktop.tabs.turnOffBodyWithCall': 'Fluxer needs to restart to apply this change. Your call will end.',
});
const STORAGE_FILE_NAME = 'native-strings.json';
const LOCALE_TAG_PATTERN = /^[A-Za-z]{2,3}(?:-[A-Za-z0-9]{1,8})*$/;

interface PersistedStrings {
	locale: string;
	strings: Record<string, string>;
}

let currentLocale = 'en-US';
let currentStrings: Record<string, string> = {...FALLBACK_STRINGS};

const subscribers = new Set<() => void>();

function getStorageFilePath(): string {
	return path.join(app.getPath('userData'), STORAGE_FILE_NAME);
}

function readPersisted(): PersistedStrings | null {
	try {
		const raw = fs.readFileSync(getStorageFilePath(), 'utf8');
		const parsed = JSON.parse(raw) as PersistedStrings;
		if (typeof parsed?.locale === 'string' && parsed.strings && typeof parsed.strings === 'object') {
			return parsed;
		}
	} catch {}
	return null;
}

function writePersisted(payload: PersistedStrings): void {
	try {
		fs.writeFileSync(getStorageFilePath(), JSON.stringify(payload), {encoding: 'utf8', mode: 0o600});
	} catch (error) {
		logger.warn('Failed to persist native strings', {error});
	}
}

export function initializeMainI18n(): void {
	const persisted = readPersisted();
	if (!persisted || !LOCALE_TAG_PATTERN.test(persisted.locale)) return;
	currentLocale = persisted.locale;
	currentStrings = {...FALLBACK_STRINGS, ...persisted.strings};
	logger.info('Loaded persisted native strings', {locale: currentLocale, count: Object.keys(persisted.strings).length});
}

export function setNativeStrings(locale: string, strings: Record<string, string>): void {
	if (!LOCALE_TAG_PATTERN.test(locale)) return;
	const next = {...FALLBACK_STRINGS, ...strings};
	if (locale === currentLocale && shallowEqualStrings(currentStrings, next)) {
		return;
	}
	currentLocale = locale;
	currentStrings = next;
	writePersisted({locale, strings});
	for (const subscriber of subscribers) {
		try {
			subscriber();
		} catch (error) {
			logger.warn('Locale subscriber threw', {error});
		}
	}
}

function shallowEqualStrings(a: Record<string, string>, b: Record<string, string>): boolean {
	const aKeys = Object.keys(a);
	if (aKeys.length !== Object.keys(b).length) return false;
	for (const key of aKeys) {
		if (a[key] !== b[key]) return false;
	}
	return true;
}

export function getNativeLocale(): string {
	return currentLocale;
}

export function t(key: string, vars?: Record<string, string>): string {
	const template = currentStrings[key] ?? FALLBACK_STRINGS[key] ?? key;
	if (!template.includes('{')) return template;
	const resolved: Record<string, string> = {appName: DESKTOP_APP_NAME, ...(vars ?? {})};
	return template.replace(/\{(\w+)\}/g, (match, name: string) => (name in resolved ? resolved[name] : match));
}

export function onLocaleChange(callback: () => void): () => void {
	subscribers.add(callback);
	return () => subscribers.delete(callback);
}
