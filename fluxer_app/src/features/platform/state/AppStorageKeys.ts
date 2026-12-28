// SPDX-License-Identifier: AGPL-3.0-or-later

import {APP_STORAGE_DRAFTS_KEY} from '@app/features/platform/state/AppStorageDatabase';
import {AuthSessionStorageKey} from '@app/features/platform/state/auth_session/AuthSessionStorage';

export const AppStorageKey = Object.freeze({
	ACCESSIBILITY_LEGACY_STORE: 'Accessibility',
	ACCOUNT_KEYBINDS: 'AccountKeybinds',
	ACCOUNT_RESET_KEPT_KEYS: 'fluxer:internal:account-reset-kept-keys',
	ACCOUNT_THEME: 'AccountTheme',
	ACCOUNT_THEME_MODE: 'AccountThemeMode',
	APP_FONT: 'AppFont',
	ATTACHMENT_URL_SIGNATURES: 'fluxer:attachments:url-signatures',
	AUTH_ACCOUNT_KEY: AuthSessionStorageKey.ActiveAccountKey,
	AUTH_DESKTOP_CLIENT_INTRO_COMPLETED: 'fluxer:auth:desktop-client-intro:completed',
	AUTH_DESKTOP_CLIENT_PERMISSIONS_SKIPPED: 'fluxer:auth:desktop-client-intro:permissions-skipped',
	AUTH_DESKTOP_CLIENT_PREFERENCES_SEEN: 'fluxer:auth:desktop-client-intro:preferences-seen',
	AUTH_DESKTOP_CLIENT_WELCOME_SEEN: 'fluxer:auth:desktop-client-intro:welcome-seen',
	AUTH_SESSION_TOKEN: AuthSessionStorageKey.Token,
	AUTH_SESSION_USER_ID: AuthSessionStorageKey.UserId,
	DELETED_KEYS: 'fluxer:internal:deleted-keys',
	FAVORITES_LOCAL_COPIES_PREFIX: 'fluxer:favorites:local-copies',
	FAVORITES_GIFS_PROVIDER_ONLY: 'fluxer:favorites:gifs-provider-only',
	FAVORITES_PICKER_SHOW_PROVIDER_GIFS: 'fluxer:favorites:picker-show-provider-gifs',
	FAVORITES_PICKER_SORT: 'fluxer:favorites:picker-sort',
	FLUXER_VOICE_ROLLOUT_PREFIX: 'fluxer:fluxer-voice:rollout-enabled',
	I18N_CHOSEN_LOCALE: 'fluxer:i18n:chosen-locale',
	INSTALLATION_THEME: 'InstallationTheme',
	MESSAGING_DRAFTS: APP_STORAGE_DRAFTS_KEY,
	MESSAGING_MESSAGE_EDIT: 'MessageEdit',
	NOTIFICATION: 'Notification',
	QUICK_CSS_EDITOR_HISTORY: 'QuickCssEditor:history:v1',
	QUICK_CSS_EDITOR_PANEL_LAYOUT: 'QuickCssEditor:panelLayout',
	QUICK_CSS_EDITOR_PLACEMENT: 'QuickCssEditor:placement',
	QUICK_CSS_EDITOR_PREFERENCES: 'QuickCssEditor:preferences',
	SSO_PENDING_CONTEXT_PREFIX: 'fluxer:sso:pending-context',
	THEME: 'Theme',
	THEME_LIBRARY_ACCOUNT_ENABLED_IDS: 'fluxer:theme-library:account-enabled-ids',
	THEME_LIBRARY_ENABLED_IDS: 'fluxer:theme-library:enabled-ids',
	THEME_LIBRARY_FOLDERS: 'fluxer:theme-library:folders',
	THEME_LIBRARY_LOCAL_FILES: 'fluxer:theme-library:local-files',
	THEME_LIBRARY_MIGRATED: 'fluxer:theme-library:migrated-to-app-storage',
	THEME_LIBRARY_THEMES: 'fluxer:theme-library:themes',
	THEME_PREBOOT_MIRROR: 'theme',
	THEME_PROFILES_MIGRATED: 'ThemeProfiles:migrated:v1',
	UI_CHANNEL_PINS_POPOUT_SIZE: 'fluxer:ui:channel-pins-popout-size',
	UI_EXPRESSION_PICKER_SIZE: 'fluxer:ui:expression-picker-size',
	UI_INBOX_OTHER_ACCOUNTS_COLLAPSED: 'fluxer:ui:inbox-other-accounts-collapsed',
	UI_INCOMING_CALL_ANCHOR: 'fluxer:ui:incoming-call-anchor',
	UI_INCOMING_CALL_POSITION: 'fluxer:ui:incoming-call-position',
	UI_INBOX_POPOUT_SIZE: 'fluxer:ui:inbox-popout-size',
	UI_SIDEBAR_WIDTH: 'fluxer:ui:sidebar-width',
	VOICE_DIRECT_RELAY_ONLY: 'fluxer:voice:direct-relay-only',
	VOICE_SETTINGS: 'VoiceSettings',
	WINDOWS_FONT_LEGACY: 'WindowsFont',
} as const);

export type AppStorageKey = (typeof AppStorageKey)[keyof typeof AppStorageKey];

export const LEGACY_APP_STORAGE_MIGRATION_MARKER_KEY = 'fluxer:migration:legacy-app-storage';
export const LEGACY_SHARED_CONTENT_REVIEW_KEY = 'fluxer:migration:shared-content-review';

export const LegacySharedContentReviewState = Object.freeze({
	PENDING: 'pending',
	DONE: 'done',
} as const);

const GLOBAL_APP_STORAGE_KEY_LOOKUP: Readonly<Record<string, true>> = Object.freeze({
	[AppStorageKey.ACCOUNT_KEYBINDS]: true,
	[AppStorageKey.APP_FONT]: true,
	[AppStorageKey.AUTH_ACCOUNT_KEY]: true,
	[AppStorageKey.AUTH_DESKTOP_CLIENT_INTRO_COMPLETED]: true,
	[AppStorageKey.AUTH_DESKTOP_CLIENT_PERMISSIONS_SKIPPED]: true,
	[AppStorageKey.AUTH_DESKTOP_CLIENT_PREFERENCES_SEEN]: true,
	[AppStorageKey.AUTH_DESKTOP_CLIENT_WELCOME_SEEN]: true,
	[AppStorageKey.AUTH_SESSION_TOKEN]: true,
	[AppStorageKey.AUTH_SESSION_USER_ID]: true,
	[AppStorageKey.I18N_CHOSEN_LOCALE]: true,
	[AppStorageKey.QUICK_CSS_EDITOR_HISTORY]: true,
	[AppStorageKey.QUICK_CSS_EDITOR_PANEL_LAYOUT]: true,
	[AppStorageKey.QUICK_CSS_EDITOR_PLACEMENT]: true,
	[AppStorageKey.QUICK_CSS_EDITOR_PREFERENCES]: true,
	[AppStorageKey.INSTALLATION_THEME]: true,
	[AppStorageKey.THEME_LIBRARY_ENABLED_IDS]: true,
	[AppStorageKey.THEME_LIBRARY_FOLDERS]: true,
	[AppStorageKey.THEME_LIBRARY_LOCAL_FILES]: true,
	[AppStorageKey.THEME_LIBRARY_MIGRATED]: true,
	[AppStorageKey.THEME_LIBRARY_THEMES]: true,
	[AppStorageKey.THEME_PROFILES_MIGRATED]: true,
	[AppStorageKey.UI_INBOX_OTHER_ACCOUNTS_COLLAPSED]: true,
	[AppStorageKey.UI_INCOMING_CALL_ANCHOR]: true,
	[AppStorageKey.UI_INCOMING_CALL_POSITION]: true,
	[AppStorageKey.WINDOWS_FONT_LEGACY]: true,
});

function keyStartsWithPrefix(key: string, prefix: AppStorageKey): boolean {
	return key.startsWith(`${prefix}:`);
}

export function favoritesLocalCopiesKey(userId: string): string {
	return `${AppStorageKey.FAVORITES_LOCAL_COPIES_PREFIX}:${userId}`;
}

export function fluxerVoiceRolloutKey(userId: string): string {
	return `${AppStorageKey.FLUXER_VOICE_ROLLOUT_PREFIX}:${userId}`;
}

export function ssoPendingContextKey(state: string): string {
	return `${AppStorageKey.SSO_PENDING_CONTEXT_PREFIX}:${encodeURIComponent(state)}`;
}

export function isSsoPendingContextKey(key: string): boolean {
	return keyStartsWithPrefix(key, AppStorageKey.SSO_PENDING_CONTEXT_PREFIX);
}

export function isGlobalAppStorageKey(key: string): boolean {
	return Object.hasOwn(GLOBAL_APP_STORAGE_KEY_LOOKUP, key) || isSsoPendingContextKey(key);
}
