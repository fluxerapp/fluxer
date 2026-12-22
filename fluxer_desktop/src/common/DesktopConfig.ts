// SPDX-License-Identifier: AGPL-3.0-or-later

import fs from 'node:fs';
import path from 'node:path';
import {BUILD_CHANNEL} from '@electron/common/BuildChannel';
import {CANARY_MIGRATED_APP_ORIGIN, CHANNEL_APP_URLS, STABLE_MIGRATED_APP_ORIGIN} from '@electron/common/Constants';
import {
	GLOBAL_SHORTCUT_DESCRIPTION_MAX_LENGTH,
	type GlobalShortcutAction,
	isGlobalShortcutAction,
} from '@electron/common/GlobalShortcutActions';
import type {
	DesktopTroubleshootingSettings,
	DesktopWindowBehaviorSettings,
	MonochromeTrayIconTone,
} from '@electron/common/Types';
import type {DesktopTabsFeature, DesktopTabsFeatures} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {
	type InstanceProductNameReport,
	readInstanceProductNameReport,
} from '@fluxer/desktop_ipc/src/InstanceProductNameContract';
import {InstanceEndpointKind, normalizeInstanceEndpoint} from '@fluxer/instance_bootstrap/src/EndpointNormalization';
import {isObjectLike as isRecord} from '@fluxer/record_utils/src/RecordGuards';
import log from 'electron-log';

export type {DesktopTroubleshootingSettings, DesktopWindowBehaviorSettings} from '@electron/common/Types';

const CONFIG_FILE_NAME = 'settings.json';
export const THEME_FOLDERS_MAX = 20;
const MINIMIZE_TO_TRAY_STORAGE_KEY_V2 = 'minimizeToTrayV2';
const CLOSE_TO_TRAY_STORAGE_KEY_V2 = 'closeToTrayV2';
const UNREAD_LAUNCHER_BADGE_STORAGE_KEY_V2 = 'unreadLauncherBadgeV2';

interface DesktopConfig extends Record<string, unknown> {
	chromiumSwitches?: ChromiumSwitchesSetting;
	window_behavior?: PersistedDesktopWindowBehaviorSettings;
	troubleshooting?: PersistedDesktopTroubleshootingSettings;
	theme_allowed_local_files?: Array<string>;
	theme_folders?: Array<string>;
	app_origin?: string;
	preboot_theme?: string;
	instance_product_names?: Array<PersistedInstanceProductName>;
	global_shortcuts?: PersistedGlobalShortcutsSettings;
	mac_screen_recording_requested?: boolean;
	tabs_enabled?: boolean;
	tabs_rail_hidden?: boolean;
	location_tabs_enabled?: boolean;
	navigation_bar_enabled?: boolean;
	rail_instance_icons?: boolean;
	global_tabs_enabled?: boolean;
	tab_guild_icons?: boolean;
}

interface PersistedInstanceProductName {
	instance_key: string;
	product_name: string;
}

export type GlobalShortcutsPortalConsent = 'unset' | 'granted' | 'declined';

interface PersistedGlobalShortcutAction {
	action: GlobalShortcutAction;
	description: string;
	preferredTrigger: string | null;
}

interface PersistedGlobalShortcutsSettings {
	portal_consent?: GlobalShortcutsPortalConsent;
	direct_input_enabled?: boolean;
	migrated?: boolean;
	last_actions?: Array<PersistedGlobalShortcutAction>;
}

export interface GlobalShortcutsSettings {
	portalConsent: GlobalShortcutsPortalConsent;
	directInputEnabled: boolean;
	migrated: boolean;
	lastActions: Array<PersistedGlobalShortcutAction>;
}

export type ChromiumSwitchesSetting = ReadonlyArray<string> | Record<string, unknown>;

interface PersistedDesktopWindowBehaviorSettings {
	showTrayIcon?: boolean;
	coloredTrayIcon?: boolean;
	monochromeTrayIconTone?: MonochromeTrayIconTone;
	darkTaskbarBadge?: boolean;
	unreadLauncherBadgeV2?: boolean;
	useNativeTitleBar?: boolean;
	minimizeToTrayV2?: boolean;
	closeToTrayV2?: boolean;
	startMinimized?: boolean;
	rememberWindowState?: boolean;
	allowTransparency?: boolean;
	smoothScrolling?: boolean;
	middleClickAutoscroll?: boolean;
}

interface PersistedDesktopTroubleshootingSettings {
	disableHardwareAcceleration?: boolean;
	disableModuleUpdates?: boolean;
}

export function isMonochromeTrayIconTone(value: unknown): value is MonochromeTrayIconTone {
	return value === 'auto' || value === 'white' || value === 'black';
}

const INSTANCE_ENDPOINT_ARGS = ['--fluxer-instance'];

const PREBOOT_THEME_PATTERN = /^[a-z0-9][a-z0-9_-]{0,63}$/u;
const INSTANCE_PRODUCT_NAMES_MAX_ENTRIES = 32;

let config: DesktopConfig = {};
let configPath: string | null = null;

function getDefaultDesktopTroubleshootingSettings(): DesktopTroubleshootingSettings {
	return {
		disableHardwareAcceleration: false,
		disableModuleUpdates: false,
	};
}

function getDefaultDesktopWindowBehaviorSettings(): DesktopWindowBehaviorSettings {
	return {
		showTrayIcon: true,
		coloredTrayIcon: false,
		monochromeTrayIconTone: 'auto',
		darkTaskbarBadge: false,
		unreadLauncherBadge: false,
		minimizeToTray: false,
		closeToTray: true,
		startMinimized: false,
		useNativeTitleBar: false,
		activeUseNativeTitleBar: false,
		rememberWindowState: true,
		allowTransparency: false,
		activeAllowTransparency: false,
		smoothScrolling: true,
		activeSmoothScrolling: true,
		middleClickAutoscroll: false,
		activeMiddleClickAutoscroll: false,
	};
}

function sanitizePersistedDesktopWindowBehaviorSettings(
	value: unknown,
): PersistedDesktopWindowBehaviorSettings | undefined {
	if (!isRecord(value)) {
		return undefined;
	}
	const settings: PersistedDesktopWindowBehaviorSettings = {};
	if (typeof value.showTrayIcon === 'boolean') {
		settings.showTrayIcon = value.showTrayIcon;
	}
	if (typeof value.coloredTrayIcon === 'boolean') {
		settings.coloredTrayIcon = value.coloredTrayIcon;
	}
	if (isMonochromeTrayIconTone(value.monochromeTrayIconTone)) {
		settings.monochromeTrayIconTone = value.monochromeTrayIconTone;
	}
	if (typeof value.darkTaskbarBadge === 'boolean') {
		settings.darkTaskbarBadge = value.darkTaskbarBadge;
	}
	const unreadLauncherBadgeV2 = value[UNREAD_LAUNCHER_BADGE_STORAGE_KEY_V2];
	if (typeof unreadLauncherBadgeV2 === 'boolean') {
		settings.unreadLauncherBadgeV2 = unreadLauncherBadgeV2;
	}
	if (typeof value.useNativeTitleBar === 'boolean') {
		settings.useNativeTitleBar = value.useNativeTitleBar;
	}
	if (typeof value.rememberWindowState === 'boolean') {
		settings.rememberWindowState = value.rememberWindowState;
	}
	if (typeof value.allowTransparency === 'boolean') {
		settings.allowTransparency = value.allowTransparency;
	}
	if (typeof value.smoothScrolling === 'boolean') {
		settings.smoothScrolling = value.smoothScrolling;
	}
	if (typeof value.middleClickAutoscroll === 'boolean') {
		settings.middleClickAutoscroll = value.middleClickAutoscroll;
	}
	if (typeof value.startMinimized === 'boolean') {
		settings.startMinimized = value.startMinimized;
	}
	const minimizeToTrayV2 = value[MINIMIZE_TO_TRAY_STORAGE_KEY_V2];
	if (typeof minimizeToTrayV2 === 'boolean') {
		settings.minimizeToTrayV2 = minimizeToTrayV2;
	}
	const closeToTrayV2 = value[CLOSE_TO_TRAY_STORAGE_KEY_V2];
	if (typeof closeToTrayV2 === 'boolean') {
		settings.closeToTrayV2 = closeToTrayV2;
	}
	return Object.keys(settings).length > 0 ? settings : undefined;
}

function sanitizePersistedDesktopTroubleshootingSettings(
	value: unknown,
): PersistedDesktopTroubleshootingSettings | undefined {
	if (!isRecord(value)) {
		return undefined;
	}
	const settings: PersistedDesktopTroubleshootingSettings = {};
	if (typeof value.disableHardwareAcceleration === 'boolean') {
		settings.disableHardwareAcceleration = value.disableHardwareAcceleration;
	}
	if (typeof value.disableModuleUpdates === 'boolean') {
		settings.disableModuleUpdates = value.disableModuleUpdates;
	}
	return Object.keys(settings).length > 0 ? settings : undefined;
}

function sanitizeChromiumSwitchesSetting(value: unknown): ChromiumSwitchesSetting | undefined {
	if (Array.isArray(value)) {
		const switches = value.filter((item): item is string => typeof item === 'string' && item.trim().length > 0);
		return switches.length > 0 ? switches : undefined;
	}
	if (isRecord(value)) {
		const switches: Record<string, unknown> = {};
		for (const [key, switchValue] of Object.entries(value)) {
			if (key.trim().length === 0) continue;
			switches[key] = switchValue;
		}
		return Object.keys(switches).length > 0 ? switches : undefined;
	}
	return undefined;
}

const PREFERRED_TRIGGER_MAX_LENGTH = 100;

function sanitizePersistedGlobalShortcutActions(value: unknown): Array<PersistedGlobalShortcutAction> | undefined {
	if (!Array.isArray(value)) {
		return undefined;
	}
	const actions: Array<PersistedGlobalShortcutAction> = [];
	const seen = new Set<string>();
	for (const item of value) {
		if (!isRecord(item) || !isGlobalShortcutAction(item.action) || seen.has(item.action)) continue;
		if (typeof item.description !== 'string') continue;
		const description = item.description.trim();
		if (description.length === 0 || description.length > GLOBAL_SHORTCUT_DESCRIPTION_MAX_LENGTH) continue;
		const preferredTrigger =
			typeof item.preferredTrigger === 'string' &&
			item.preferredTrigger.length > 0 &&
			item.preferredTrigger.length <= PREFERRED_TRIGGER_MAX_LENGTH
				? item.preferredTrigger
				: null;
		seen.add(item.action);
		actions.push({action: item.action, description, preferredTrigger});
	}
	return actions.length > 0 ? actions : undefined;
}

function sanitizePersistedGlobalShortcutsSettings(value: unknown): PersistedGlobalShortcutsSettings | undefined {
	if (!isRecord(value)) {
		return undefined;
	}
	const settings: PersistedGlobalShortcutsSettings = {};
	if (value.portal_consent === 'unset' || value.portal_consent === 'granted' || value.portal_consent === 'declined') {
		settings.portal_consent = value.portal_consent;
	}
	if (typeof value.direct_input_enabled === 'boolean') {
		settings.direct_input_enabled = value.direct_input_enabled;
	}
	if (typeof value.migrated === 'boolean') {
		settings.migrated = value.migrated;
	}
	const lastActions = sanitizePersistedGlobalShortcutActions(value.last_actions);
	if (lastActions) {
		settings.last_actions = lastActions;
	}
	return Object.keys(settings).length > 0 ? settings : undefined;
}

function normalizeGlobalShortcutsSettings(settings?: PersistedGlobalShortcutsSettings): GlobalShortcutsSettings {
	return {
		portalConsent: settings?.portal_consent ?? 'unset',
		directInputEnabled: settings?.direct_input_enabled ?? false,
		migrated: settings?.migrated ?? false,
		lastActions: settings?.last_actions ? settings.last_actions.map((entry) => ({...entry})) : [],
	};
}

function serializeGlobalShortcutsSettings(settings: GlobalShortcutsSettings): PersistedGlobalShortcutsSettings {
	return {
		portal_consent: settings.portalConsent,
		direct_input_enabled: settings.directInputEnabled,
		migrated: settings.migrated,
		...(settings.lastActions.length > 0 ? {last_actions: settings.lastActions.map((entry) => ({...entry}))} : {}),
	};
}

function getLegacyWebAppOrigin(): string {
	return new URL(CHANNEL_APP_URLS[BUILD_CHANNEL]).origin;
}

function getMigratedAppOrigin(): string {
	return BUILD_CHANNEL === 'canary' ? CANARY_MIGRATED_APP_ORIGIN : STABLE_MIGRATED_APP_ORIGIN;
}

function getOfficialAppOrigins(): Array<string> {
	return [getLegacyWebAppOrigin(), getMigratedAppOrigin()];
}

function sanitizeAppOrigin(value: unknown): string | undefined {
	return typeof value === 'string' && getOfficialAppOrigins().includes(value) ? value : undefined;
}

function sanitizePrebootTheme(value: unknown): string | undefined {
	return typeof value === 'string' && PREBOOT_THEME_PATTERN.test(value) ? value : undefined;
}

function sanitizeInstanceProductNames(value: unknown): Array<PersistedInstanceProductName> | undefined {
	if (!Array.isArray(value)) {
		return undefined;
	}
	const entries: Array<PersistedInstanceProductName> = [];
	const seen = new Set<string>();
	for (const item of value) {
		if (!isRecord(item)) continue;
		const report = readInstanceProductNameReport({instanceKey: item.instance_key, productName: item.product_name});
		if (report === null || seen.has(report.instanceKey)) continue;
		seen.add(report.instanceKey);
		entries.push({instance_key: report.instanceKey, product_name: report.productName});
		if (entries.length === INSTANCE_PRODUCT_NAMES_MAX_ENTRIES) break;
	}
	return entries.length > 0 ? entries : undefined;
}

function sanitizeDesktopConfig(value: unknown): DesktopConfig {
	if (!isRecord(value)) {
		return {};
	}
	const nextConfig: DesktopConfig = {...value};
	delete nextConfig.app_url;
	const appOrigin = sanitizeAppOrigin(value.app_origin);
	if (appOrigin) {
		nextConfig.app_origin = appOrigin;
	} else {
		delete nextConfig.app_origin;
	}
	const chromiumSwitches = sanitizeChromiumSwitchesSetting(value.chromiumSwitches);
	if (chromiumSwitches) {
		nextConfig.chromiumSwitches = chromiumSwitches;
	} else {
		delete nextConfig.chromiumSwitches;
	}
	const windowBehavior = sanitizePersistedDesktopWindowBehaviorSettings(value.window_behavior);
	if (windowBehavior) {
		nextConfig.window_behavior = windowBehavior;
	} else {
		delete nextConfig.window_behavior;
	}
	const troubleshooting = sanitizePersistedDesktopTroubleshootingSettings(value.troubleshooting);
	if (troubleshooting) {
		nextConfig.troubleshooting = troubleshooting;
	} else {
		delete nextConfig.troubleshooting;
	}
	const globalShortcuts = sanitizePersistedGlobalShortcutsSettings(value.global_shortcuts);
	if (globalShortcuts) {
		nextConfig.global_shortcuts = globalShortcuts;
	} else {
		delete nextConfig.global_shortcuts;
	}
	if (value.mac_screen_recording_requested === true) {
		nextConfig.mac_screen_recording_requested = true;
	} else {
		delete nextConfig.mac_screen_recording_requested;
	}
	if (value.tabs_enabled === true) {
		nextConfig.tabs_enabled = true;
	} else {
		delete nextConfig.tabs_enabled;
	}
	if (value.tabs_rail_hidden === true) {
		nextConfig.tabs_rail_hidden = true;
	} else {
		delete nextConfig.tabs_rail_hidden;
	}
	if (typeof value.location_tabs_enabled !== 'boolean') delete nextConfig.location_tabs_enabled;
	if (typeof value.navigation_bar_enabled !== 'boolean') delete nextConfig.navigation_bar_enabled;
	if (typeof value.rail_instance_icons !== 'boolean') delete nextConfig.rail_instance_icons;
	if (typeof value.global_tabs_enabled !== 'boolean') delete nextConfig.global_tabs_enabled;
	if (typeof value.tab_guild_icons !== 'boolean') delete nextConfig.tab_guild_icons;
	if (Array.isArray(value.theme_allowed_local_files)) {
		nextConfig.theme_allowed_local_files = value.theme_allowed_local_files.filter(
			(item): item is string => typeof item === 'string' && item.trim().length > 0,
		);
	} else {
		delete nextConfig.theme_allowed_local_files;
	}
	if (Array.isArray(value.theme_folders)) {
		nextConfig.theme_folders = value.theme_folders
			.filter((item): item is string => typeof item === 'string' && item.trim().length > 0)
			.slice(0, THEME_FOLDERS_MAX);
	} else {
		delete nextConfig.theme_folders;
	}
	const prebootTheme = sanitizePrebootTheme(value.preboot_theme);
	if (prebootTheme) {
		nextConfig.preboot_theme = prebootTheme;
	} else {
		delete nextConfig.preboot_theme;
	}
	const instanceProductNames = sanitizeInstanceProductNames(value.instance_product_names);
	if (instanceProductNames) {
		nextConfig.instance_product_names = instanceProductNames;
	} else {
		delete nextConfig.instance_product_names;
	}
	return nextConfig;
}

function firstBoolean(fallback: boolean, ...values: ReadonlyArray<unknown>): boolean {
	for (const value of values) {
		if (typeof value === 'boolean') {
			return value;
		}
	}
	return fallback;
}

function normalizeDesktopWindowBehaviorSettings(
	settings?: PersistedDesktopWindowBehaviorSettings & Partial<DesktopWindowBehaviorSettings>,
): DesktopWindowBehaviorSettings {
	const defaults = getDefaultDesktopWindowBehaviorSettings();
	const normalized = {
		showTrayIcon: firstBoolean(defaults.showTrayIcon, settings?.showTrayIcon),
		coloredTrayIcon: firstBoolean(defaults.coloredTrayIcon, settings?.coloredTrayIcon),
		monochromeTrayIconTone: isMonochromeTrayIconTone(settings?.monochromeTrayIconTone)
			? settings.monochromeTrayIconTone
			: defaults.monochromeTrayIconTone,
		darkTaskbarBadge: firstBoolean(defaults.darkTaskbarBadge, settings?.darkTaskbarBadge),
		unreadLauncherBadge: firstBoolean(
			defaults.unreadLauncherBadge,
			settings?.unreadLauncherBadge,
			settings?.unreadLauncherBadgeV2,
		),
		minimizeToTray: firstBoolean(defaults.minimizeToTray, settings?.minimizeToTray, settings?.minimizeToTrayV2),
		closeToTray: firstBoolean(defaults.closeToTray, settings?.closeToTray, settings?.closeToTrayV2),
		startMinimized: firstBoolean(defaults.startMinimized, settings?.startMinimized),
		useNativeTitleBar: firstBoolean(defaults.useNativeTitleBar, settings?.useNativeTitleBar),
		activeUseNativeTitleBar: firstBoolean(
			defaults.useNativeTitleBar,
			settings?.activeUseNativeTitleBar,
			settings?.useNativeTitleBar,
		),
		rememberWindowState: firstBoolean(defaults.rememberWindowState, settings?.rememberWindowState),
		allowTransparency: firstBoolean(defaults.allowTransparency, settings?.allowTransparency),
		activeAllowTransparency: firstBoolean(
			defaults.allowTransparency,
			settings?.activeAllowTransparency,
			settings?.allowTransparency,
		),
		smoothScrolling: firstBoolean(defaults.smoothScrolling, settings?.smoothScrolling),
		activeSmoothScrolling: firstBoolean(
			defaults.smoothScrolling,
			settings?.activeSmoothScrolling,
			settings?.smoothScrolling,
		),
		middleClickAutoscroll: firstBoolean(defaults.middleClickAutoscroll, settings?.middleClickAutoscroll),
		activeMiddleClickAutoscroll: firstBoolean(
			defaults.middleClickAutoscroll,
			settings?.activeMiddleClickAutoscroll,
			settings?.middleClickAutoscroll,
		),
	};
	if (!normalized.showTrayIcon) {
		normalized.minimizeToTray = false;
		normalized.closeToTray = false;
		normalized.startMinimized = false;
	}
	return normalized;
}

function serializeDesktopWindowBehaviorSettings(
	settings: DesktopWindowBehaviorSettings,
): PersistedDesktopWindowBehaviorSettings {
	return {
		showTrayIcon: settings.showTrayIcon,
		coloredTrayIcon: settings.coloredTrayIcon,
		monochromeTrayIconTone: settings.monochromeTrayIconTone,
		darkTaskbarBadge: settings.darkTaskbarBadge,
		useNativeTitleBar: settings.useNativeTitleBar,
		rememberWindowState: settings.rememberWindowState,
		allowTransparency: settings.allowTransparency,
		smoothScrolling: settings.smoothScrolling,
		middleClickAutoscroll: settings.middleClickAutoscroll,
		startMinimized: settings.startMinimized,
		[MINIMIZE_TO_TRAY_STORAGE_KEY_V2]: settings.minimizeToTray,
		[CLOSE_TO_TRAY_STORAGE_KEY_V2]: settings.closeToTray,
		[UNREAD_LAUNCHER_BADGE_STORAGE_KEY_V2]: settings.unreadLauncherBadge,
	};
}

function normalizeDesktopTroubleshootingSettings(
	settings?: PersistedDesktopTroubleshootingSettings | Partial<DesktopTroubleshootingSettings>,
): DesktopTroubleshootingSettings {
	const defaults = getDefaultDesktopTroubleshootingSettings();
	return {
		disableHardwareAcceleration: firstBoolean(
			defaults.disableHardwareAcceleration,
			settings?.disableHardwareAcceleration,
		),
		disableModuleUpdates: firstBoolean(defaults.disableModuleUpdates, settings?.disableModuleUpdates),
	};
}

function serializeDesktopTroubleshootingSettings(
	settings: DesktopTroubleshootingSettings,
): PersistedDesktopTroubleshootingSettings {
	return {
		disableHardwareAcceleration: settings.disableHardwareAcceleration,
		disableModuleUpdates: settings.disableModuleUpdates,
	};
}

function saveDesktopConfig(): void {
	if (!configPath) {
		log.warn('Desktop config path not initialised; cannot save settings');
		return;
	}
	const tempPath = `${configPath}.${process.pid}.tmp`;
	try {
		fs.writeFileSync(tempPath, JSON.stringify(config, null, 2), 'utf-8');
		fs.renameSync(tempPath, configPath);
		log.debug('Saved desktop config to', configPath);
	} catch (error) {
		log.error('Failed to save desktop config:', error);
		try {
			fs.rmSync(tempPath, {force: true});
		} catch {}
	}
}

export function loadDesktopConfig(userDataPath: string): void {
	configPath = path.join(userDataPath, CONFIG_FILE_NAME);
	try {
		if (fs.existsSync(configPath)) {
			const data = fs.readFileSync(configPath, 'utf-8');
			config = sanitizeDesktopConfig(JSON.parse(data));
			log.info('Loaded desktop config from', configPath);
		}
	} catch (error) {
		log.error('Failed to load desktop config:', error);
	}
	config.location_tabs_enabled ??= config.tabs_enabled === true;
	config.navigation_bar_enabled ??= config.tabs_enabled === true;
}

export function getLegacyAppOrigin(): string {
	const migratedAppOrigin = getMigratedAppOrigin();
	return config.app_origin === migratedAppOrigin ? migratedAppOrigin : getLegacyWebAppOrigin();
}

export function getLaunchInstanceEndpointOverride(argv: ReadonlyArray<string> = process.argv): string | null {
	let raw: string | null = null;
	for (let index = 0; index < argv.length; index += 1) {
		const arg = argv[index];
		for (const name of INSTANCE_ENDPOINT_ARGS) {
			if (arg === name) {
				const next = argv[index + 1];
				raw = next && !next.startsWith('--') ? next : '';
			} else if (arg.startsWith(`${name}=`)) {
				raw = arg.slice(name.length + 1);
			}
		}
	}
	if (raw === null) {
		return null;
	}
	if (process.defaultApp !== true) {
		throw new Error('--fluxer-instance is only accepted in a development build');
	}
	const endpoint = normalizeInstanceEndpoint(raw.trim(), InstanceEndpointKind.API);
	if (endpoint == null || !endpoint.includes('://')) {
		throw new Error('--fluxer-instance requires an absolute http(s) API endpoint');
	}
	return endpoint;
}

export function getConfiguredChromiumSwitches(): ChromiumSwitchesSetting | undefined {
	return sanitizeChromiumSwitchesSetting(config.chromiumSwitches);
}

export function getDesktopWindowBehaviorSettings(): DesktopWindowBehaviorSettings {
	return normalizeDesktopWindowBehaviorSettings(config.window_behavior);
}

export function setDesktopWindowBehaviorSettings(
	settings: Partial<DesktopWindowBehaviorSettings>,
): DesktopWindowBehaviorSettings {
	config.window_behavior = serializeDesktopWindowBehaviorSettings(
		normalizeDesktopWindowBehaviorSettings({
			...getDesktopWindowBehaviorSettings(),
			...settings,
		}),
	);
	saveDesktopConfig();
	return getDesktopWindowBehaviorSettings();
}

export function getDesktopTroubleshootingSettings(): DesktopTroubleshootingSettings {
	return normalizeDesktopTroubleshootingSettings(config.troubleshooting);
}

export function setDesktopTroubleshootingSettings(
	settings: Partial<DesktopTroubleshootingSettings>,
): DesktopTroubleshootingSettings {
	config.troubleshooting = serializeDesktopTroubleshootingSettings(
		normalizeDesktopTroubleshootingSettings({
			...getDesktopTroubleshootingSettings(),
			...settings,
		}),
	);
	saveDesktopConfig();
	return getDesktopTroubleshootingSettings();
}

export function getGlobalShortcutsSettings(): GlobalShortcutsSettings {
	return normalizeGlobalShortcutsSettings(config.global_shortcuts);
}

export function setGlobalShortcutsSettings(settings: Partial<GlobalShortcutsSettings>): GlobalShortcutsSettings {
	config.global_shortcuts = serializeGlobalShortcutsSettings({
		...getGlobalShortcutsSettings(),
		...settings,
	});
	saveDesktopConfig();
	return getGlobalShortcutsSettings();
}

export function getAllowedThemeLocalFiles(): Array<string> {
	return Array.isArray(config.theme_allowed_local_files) ? [...config.theme_allowed_local_files] : [];
}

export function addAllowedThemeLocalFiles(paths: ReadonlyArray<string>): Array<string> {
	const next = new Set(getAllowedThemeLocalFiles());
	for (const filePath of paths) {
		if (filePath.trim().length > 0) {
			next.add(filePath);
		}
	}
	config.theme_allowed_local_files = [...next].sort();
	saveDesktopConfig();
	return getAllowedThemeLocalFiles();
}

export function getThemeFolders(): Array<string> {
	return Array.isArray(config.theme_folders) ? [...config.theme_folders] : [];
}

export function canAddThemeFolder(folder: string): boolean {
	const current = getThemeFolders();
	return current.includes(folder) || current.length < THEME_FOLDERS_MAX;
}

export function addThemeFolder(folder: string): void {
	const current = getThemeFolders();
	if (current.includes(folder) || current.length >= THEME_FOLDERS_MAX) return;
	config.theme_folders = [...current, folder];
	saveDesktopConfig();
}

export function removeThemeFolder(folder: string): void {
	const current = getThemeFolders();
	if (!current.includes(folder)) return;
	config.theme_folders = current.filter((entry) => entry !== folder);
	saveDesktopConfig();
}

export function getPrebootTheme(): string | null {
	return sanitizePrebootTheme(config.preboot_theme) ?? null;
}

export function setPrebootTheme(theme: string): void {
	const sanitized = sanitizePrebootTheme(theme);
	if (sanitized === undefined || sanitized === getPrebootTheme()) {
		return;
	}
	config.preboot_theme = sanitized;
	saveDesktopConfig();
}

export function getLaunchProductName(): string | null {
	return sanitizeInstanceProductNames(config.instance_product_names)?.[0]?.product_name ?? null;
}

export function getInstanceProductName(instanceKey: string | null): string | null {
	if (instanceKey === null) return null;
	const entries = sanitizeInstanceProductNames(config.instance_product_names) ?? [];
	return entries.find((entry) => entry.instance_key === instanceKey)?.product_name ?? null;
}

export function rememberInstanceProductName(accepted: InstanceProductNameReport, promote: boolean): void {
	const current = sanitizeInstanceProductNames(config.instance_product_names) ?? [];
	const index = current.findIndex((entry) => entry.instance_key === accepted.instanceKey);
	const entry = {instance_key: accepted.instanceKey, product_name: accepted.productName};
	let next: Array<PersistedInstanceProductName>;
	if (promote) {
		if (index === 0 && current[0]?.product_name === accepted.productName) return;
		next = [entry, ...current.filter((existing) => existing.instance_key !== accepted.instanceKey)];
	} else {
		if (index >= 0 && current[index]?.product_name === accepted.productName) return;
		next = index >= 0 ? current.map((existing, at) => (at === index ? entry : existing)) : [...current, entry];
	}
	config.instance_product_names = next.slice(0, INSTANCE_PRODUCT_NAMES_MAX_ENTRIES);
	saveDesktopConfig();
}

export function hasRequestedMacScreenRecording(): boolean {
	return config.mac_screen_recording_requested === true;
}

export function markMacScreenRecordingRequested(): void {
	if (config.mac_screen_recording_requested === true) {
		return;
	}
	config.mac_screen_recording_requested = true;
	saveDesktopConfig();
}

export function getTabsEnabledSetting(): boolean {
	return config.tabs_enabled === true;
}

export function setTabsEnabledSetting(enabled: boolean): void {
	if (getTabsEnabledSetting() === enabled) {
		return;
	}
	if (enabled) {
		config.tabs_enabled = true;
	} else {
		delete config.tabs_enabled;
	}
	saveDesktopConfig();
}

export function getTabsFeaturesSetting(): DesktopTabsFeatures {
	return {
		locationTabs: config.location_tabs_enabled === true,
		navigationBar: config.navigation_bar_enabled === true,
		railInstanceIcons: config.rail_instance_icons === true,
		globalTabs: config.global_tabs_enabled === true,
		tabGuildIcons: config.tab_guild_icons !== false,
	};
}

const TABS_FEATURE_CONFIG_KEYS = Object.freeze({
	locationTabs: 'location_tabs_enabled',
	navigationBar: 'navigation_bar_enabled',
	railInstanceIcons: 'rail_instance_icons',
	globalTabs: 'global_tabs_enabled',
	tabGuildIcons: 'tab_guild_icons',
} as const satisfies Record<DesktopTabsFeature, keyof DesktopConfig>);

export function setTabsFeatureSetting(feature: DesktopTabsFeature, enabled: boolean): void {
	const key = TABS_FEATURE_CONFIG_KEYS[feature];
	if (config[key] === enabled) {
		return;
	}
	config[key] = enabled;
	saveDesktopConfig();
}

export function getTabsRailHiddenSetting(): boolean {
	return config.tabs_rail_hidden === true;
}

export function setTabsRailHiddenSetting(hidden: boolean): void {
	if (getTabsRailHiddenSetting() === hidden) {
		return;
	}
	if (hidden) {
		config.tabs_rail_hidden = true;
	} else {
		delete config.tabs_rail_hidden;
	}
	saveDesktopConfig();
}

export function clearAllowedThemeLocalFiles(): void {
	delete config.theme_allowed_local_files;
	delete config.theme_folders;
	saveDesktopConfig();
}
