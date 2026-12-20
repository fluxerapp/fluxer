// SPDX-License-Identifier: AGPL-3.0-or-later

import fs from 'node:fs';
import {DESKTOP_APP_URL, WINDOW_SHOWN_CHANGE_CHANNEL} from '@electron/common/Constants';
import {createChildLogger} from '@electron/common/Logger';
import {installShellSession} from '@electron/main/AccountViewSession';
import {getDesktopDistributionPath} from '@electron/main/DesktopDistributionPath';
import {t} from '@electron/main/MainI18n';
import {
	applyTitlebarScale,
	closeWindowFromUser,
	getActiveUseNativeTitleBar,
	getAppViewBackgroundColor,
} from '@electron/main/Window';
import {isWindowShown} from '@electron/main/WindowShown';
import {DESKTOP_TABS_RAIL_DOCUMENT} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
import {
	NATIVE_TITLEBAR_CLOSE_HOVER_BACKGROUND,
	NATIVE_TITLEBAR_CONTROL_ICON_PATH,
	NATIVE_TITLEBAR_CONTROL_ICON_SIZE_PX,
	NATIVE_TITLEBAR_CONTROL_WIDTH_PX,
} from '@fluxer/desktop_ipc/src/NativeTitlebarShell';
import {type BrowserWindow, session, View, WebContentsView} from 'electron';

const log = createChildLogger('AccountViewFrame');

function sendWindowShown(view: WebContentsView, shown: boolean): void {
	if (!view.webContents.isDestroyed()) view.webContents.send(WINDOW_SHOWN_CHANGE_CHANNEL, shown);
}

export const RAIL_WIDTH = 56;
const RAIL_PARTITION = 'fluxer-shell-rail';
const RAIL_CRASH_WINDOW_MS = 60_000;
const RAIL_CRASH_RELOAD_LIMIT = 3;
const CRASH_PARTITION = 'fluxer-shell-crash';
const CRASH_RELOAD_URL = 'https://reload.fluxer.invalid/';
const CRASH_MINIMIZE_URL = 'https://minimize.fluxer.invalid/';
const CRASH_MAXIMIZE_URL = 'https://maximize.fluxer.invalid/';
const CRASH_CLOSE_URL = 'https://close.fluxer.invalid/';
export const TITLEBAR_HEIGHT = 32;
const CRASH_FONT_FILES = Object.freeze([
	{file: 'FluxerSans-Regular.woff2', weight: 400},
	{file: 'FluxerSans-Medium.woff2', weight: 500},
]);

interface CrashPalette {
	readonly background: string;
	readonly text: string;
	readonly muted: string;
	readonly hover: string;
	readonly button: string;
	readonly buttonText: string;
}

const CRASH_PALETTES: Readonly<Record<string, CrashPalette>> = Object.freeze({
	light: {
		background: '#ebecef',
		text: '#1a181e',
		muted: '#55535c',
		hover: 'rgb(0 0 0 / 0.06)',
		button: '#4641d9',
		buttonText: '#ffffff',
	},
	dark: {
		background: '#1a181e',
		text: '#f2f2f4',
		muted: '#a8a6ae',
		hover: 'rgb(255 255 255 / 0.06)',
		button: '#4641d9',
		buttonText: '#ffffff',
	},
	coal: {
		background: '#020203',
		text: '#f2f2f4',
		muted: '#a8a6ae',
		hover: 'rgb(255 255 255 / 0.07)',
		button: '#4641d9',
		buttonText: '#ffffff',
	},
	dark_legacy: {
		background: '#191b20',
		text: '#f2f3f5',
		muted: '#a9adb6',
		hover: 'rgb(255 255 255 / 0.06)',
		button: '#4641d9',
		buttonText: '#ffffff',
	},
});

let crashFontFaces: string | null = null;

function readCrashFontFaces(): string {
	if (crashFontFaces !== null) return crashFontFaces;
	const faces: Array<string> = [];
	for (const {file, weight} of CRASH_FONT_FILES) {
		try {
			const data = fs.readFileSync(getDesktopDistributionPath('splash', 'fonts', file)).toString('base64');
			faces.push(
				`@font-face{font-family:"Fluxer Sans";src:url(data:font/woff2;base64,${data}) format("woff2");font-weight:${weight.toString()};font-style:normal}`,
			);
		} catch (error) {
			log.warn('Could not read a font for the crash panel', {error});
		}
	}
	crashFontFaces = faces.join('');
	return crashFontFaces;
}

function controlIcon(path: string): string {
	const size = NATIVE_TITLEBAR_CONTROL_ICON_SIZE_PX.toString();
	return `<svg viewBox="0 0 256 256" width="${size}" height="${size}" fill="currentColor" aria-hidden="true"><path d="${path}"/></svg>`;
}

function windowControlsHtml(maximized: boolean): string {
	if (process.platform === 'darwin' || getActiveUseNativeTitleBar()) return '';
	const control = (url: string, label: string, path: string, extraClass = ''): string =>
		`<a class="control${extraClass}" href="${url}" aria-label="${escapeHtml(label)}" title="${escapeHtml(label)}">${controlIcon(path)}</a>`;
	return (
		'<nav class="controls">' +
		control(CRASH_MINIMIZE_URL, t('desktop.tabs.windowMinimize'), NATIVE_TITLEBAR_CONTROL_ICON_PATH.minimize) +
		control(
			CRASH_MAXIMIZE_URL,
			t('desktop.tabs.windowMaximize'),
			maximized ? NATIVE_TITLEBAR_CONTROL_ICON_PATH.restore : NATIVE_TITLEBAR_CONTROL_ICON_PATH.maximize,
		) +
		control(CRASH_CLOSE_URL, t('desktop.tabs.windowClose'), NATIVE_TITLEBAR_CONTROL_ICON_PATH.close, ' close') +
		'</nav>'
	);
}

function escapeHtml(value: string): string {
	return value.replace(/[&<>"']/gu, (character) => `&#${character.charCodeAt(0).toString()};`);
}

function crashPalette(theme: string): CrashPalette {
	return CRASH_PALETTES[theme] ?? CRASH_PALETTES.dark;
}

function crashPanelUrl(palette: CrashPalette, maximized: boolean): string {
	const html = `<!DOCTYPE html><html><head><meta charset="utf-8"><meta http-equiv="Content-Security-Policy" content="default-src 'none'; style-src 'unsafe-inline'; font-src data:"><style>
${readCrashFontFaces()}
html,body{margin:0;height:100%;background:${palette.background};color:${palette.text};font-family:"Fluxer Sans",system-ui,sans-serif}
body{display:flex;flex-direction:column}
header{flex:0 0 ${TITLEBAR_HEIGHT.toString()}px;display:flex;justify-content:flex-end;-webkit-app-region:drag}
.controls{display:flex;-webkit-app-region:no-drag}
.control{display:grid;place-items:center;width:${NATIVE_TITLEBAR_CONTROL_WIDTH_PX.toString()}px;height:${TITLEBAR_HEIGHT.toString()}px;color:${palette.muted}}
.control:hover{background:${palette.hover};color:${palette.text}}
.control.close:hover{background:${NATIVE_TITLEBAR_CLOSE_HOVER_BACKGROUND};color:#fff}
main{flex:1;display:flex;flex-direction:column;align-items:center;justify-content:center;gap:8px;text-align:center;padding:24px;box-sizing:border-box}
h1{font-size:20px;font-weight:500;margin:0}
p{font-size:14px;margin:0 0 16px;color:${palette.muted}}
.reload{display:inline-flex;align-items:center;height:36px;padding:0 16px;border-radius:6px;background:${palette.button};color:${palette.buttonText};font-size:14px;font-weight:500;text-decoration:none}
</style></head><body><header>${windowControlsHtml(maximized)}</header><main><h1>${escapeHtml(t('desktop.tabs.crashTitle'))}</h1><p>${escapeHtml(t('desktop.tabs.crashBody'))}</p><a class="reload" href="${CRASH_RELOAD_URL}">${escapeHtml(t('desktop.tabs.crashReload'))}</a></main></body></html>`;
	return `data:text/html;charset=utf-8,${encodeURIComponent(html)}`;
}

export interface AccountViewFrameDependencies {
	readonly theme: () => string;
	readonly onReloadCrashed: () => void;
	readonly onRailReady: (contents: Electron.WebContents) => void;
	readonly onLayout: (railVisible: boolean) => void;
	readonly backgroundViews: () => ReadonlyArray<WebContentsView>;
}

export class AccountViewFrame {
	private readonly backdrop = new View();
	private background: string;
	private windowBackgroundStale = true;
	private readonly railView: WebContentsView;
	private crashView: WebContentsView | null = null;
	private activeView: WebContentsView | null = null;
	private railVisible = false;
	private railOverlayWidth = 0;
	private scale = 1;
	private railCrashTimes: Array<number> = [];
	private crashVisible = false;

	public constructor(
		private readonly window: BrowserWindow,
		private readonly deps: AccountViewFrameDependencies,
	) {
		this.background = getAppViewBackgroundColor(deps.theme());
		this.backdrop.setBackgroundColor(this.background);
		window.contentView.addChildView(this.backdrop, 0);
		const railSession = session.fromPartition(RAIL_PARTITION);
		installShellSession(railSession, true);
		this.railView = new WebContentsView({
			webPreferences: {
				session: railSession,
				preload: getDesktopDistributionPath('preload', 'rail.cjs'),
				sandbox: true,
				contextIsolation: true,
				nodeIntegration: false,
				spellcheck: false,
				webSecurity: true,
			},
		});
		this.railView.setBackgroundColor('#00000000');
		const railContents = this.railView.webContents;
		railContents.setWindowOpenHandler(() => ({action: 'deny'}));
		railContents.on('will-navigate', (event) => event.preventDefault());
		railContents.on('render-process-gone', (_event, details) => {
			const now = Date.now();
			this.railCrashTimes = [...this.railCrashTimes.filter((at) => now - at < RAIL_CRASH_WINDOW_MS), now];
			this.railOverlayWidth = 0;
			this.layout();
			if (this.railCrashTimes.length > RAIL_CRASH_RELOAD_LIMIT) {
				log.error('The account rail renderer keeps stopping, leaving it unloaded', {reason: details.reason});
				return;
			}
			log.warn('The account rail renderer stopped, reloading only the rail', {reason: details.reason});
			if (!railContents.isDestroyed()) railContents.reload();
		});
		railContents.on('did-finish-load', () => {
			railContents.setZoomFactor(this.scale);
			this.deps.onRailReady(railContents);
		});
		void railContents.loadURL(`${DESKTOP_APP_URL}${DESKTOP_TABS_RAIL_DOCUMENT}`).catch((error: unknown) => {
			log.error('Failed to load the account rail', {error});
		});
		window.contentView.on('bounds-changed', () => this.layout());
		window.on('maximize', () => this.refreshCrashPanel());
		window.on('unmaximize', () => this.refreshCrashPanel());
		window.on('leave-full-screen', () => this.syncWindowBackground());
		window.on('focus', () => {
			if (this.activeView !== null && !this.activeView.webContents.isDestroyed()) {
				this.activeView.webContents.focus();
			}
		});
	}

	public get railContents(): Electron.WebContents {
		return this.railView.webContents;
	}

	public get uiScale(): number {
		return this.scale;
	}

	public setUiScale(scale: number): void {
		if (this.scale === scale) return;
		this.scale = scale;
		if (!this.railView.webContents.isDestroyed()) this.railView.webContents.setZoomFactor(scale);
		applyTitlebarScale(this.window, scale);
		this.layout();
	}

	private railWidth(): number {
		return this.railVisible ? Math.round(RAIL_WIDTH * this.scale) : 0;
	}

	public isRailVisible(): boolean {
		return this.railVisible;
	}

	public setRailVisible(visible: boolean): void {
		if (this.railVisible === visible) return;
		this.railVisible = visible;
		if (visible) {
			this.window.contentView.addChildView(this.railView);
		} else {
			this.window.contentView.removeChildView(this.railView);
		}
		this.layout();
		this.deps.onLayout(visible);
	}

	public setRailOverlayWidth(width: number): void {
		if (this.railOverlayWidth === width) return;
		this.railOverlayWidth = width;
		if (this.railVisible && width > 0) {
			this.window.contentView.addChildView(this.railView);
		}
		this.layout();
	}

	public show(view: WebContentsView | null, crashed: boolean): void {
		const previous = this.activeView;
		this.activeView = view;
		if (view !== null) {
			view.setVisible(true);
			this.window.contentView.addChildView(view);
			if (previous !== view) sendWindowShown(view, isWindowShown(this.window));
		}
		this.setCrashPanel(crashed);
		if (this.railVisible && this.railOverlayWidth > 0) this.window.contentView.addChildView(this.railView);
		this.layout();
		if (previous !== null && previous !== view) this.moveToBackground(previous);
		if (view !== null && !crashed && this.window.isFocused() && !view.webContents.isDestroyed()) {
			view.webContents.focus();
		}
	}

	public detach(view: WebContentsView): void {
		if (this.activeView === view) {
			this.activeView = null;
		}
		this.moveToBackground(view);
	}

	private moveToBackground(view: WebContentsView): void {
		if (this.window.isDestroyed()) return;
		view.setVisible(false);
		this.window.contentView.removeChildView(view);
		sendWindowShown(view, false);
	}

	public focusRail(): void {
		if (this.railVisible && !this.railView.webContents.isDestroyed()) {
			this.railView.webContents.focus();
		}
	}

	public applyTheme(): void {
		const background = getAppViewBackgroundColor(this.deps.theme());
		if (background !== this.background) {
			this.background = background;
			this.backdrop.setBackgroundColor(background);
			this.windowBackgroundStale = true;
		}
		this.syncWindowBackground();
		this.refreshCrashPanel();
	}

	private syncWindowBackground(): void {
		if (!this.windowBackgroundStale || this.window.isDestroyed() || this.window.isFullScreen()) return;
		this.windowBackgroundStale = false;
		this.window.setBackgroundColor(this.background);
	}

	private refreshCrashPanel(): void {
		if (this.crashVisible) this.setCrashPanel(true);
	}

	public reloadRail(): void {
		this.railCrashTimes = [];
		if (!this.railView.webContents.isDestroyed()) this.railView.webContents.reload();
	}

	public dispose(): void {
		if (!this.railView.webContents.isDestroyed()) this.railView.webContents.close();
		if (this.crashView !== null && !this.crashView.webContents.isDestroyed()) this.crashView.webContents.close();
		this.crashView = null;
	}

	private setCrashPanel(visible: boolean): void {
		this.crashVisible = visible;
		if (!visible) {
			if (this.crashView !== null) this.window.contentView.removeChildView(this.crashView);
			return;
		}
		if (this.crashView === null || this.crashView.webContents.isDestroyed()) {
			const crashSession = session.fromPartition(CRASH_PARTITION);
			installShellSession(crashSession, false);
			const crashView = new WebContentsView({
				webPreferences: {
					session: crashSession,
					sandbox: true,
					contextIsolation: true,
					nodeIntegration: false,
					javascript: false,
					spellcheck: false,
				},
			});
			crashView.webContents.setWindowOpenHandler(() => ({action: 'deny'}));
			crashView.webContents.on('will-navigate', (event, url) => {
				event.preventDefault();
				this.onCrashPanelLink(url);
			});
			this.crashView = crashView;
		}
		const palette = crashPalette(this.deps.theme());
		this.crashView.setBackgroundColor(palette.background);
		void this.crashView.webContents.loadURL(crashPanelUrl(palette, this.window.isMaximized())).catch(() => undefined);
		this.window.contentView.addChildView(this.crashView);
	}

	private onCrashPanelLink(url: string): void {
		switch (url) {
			case CRASH_RELOAD_URL:
				this.deps.onReloadCrashed();
				return;
			case CRASH_MINIMIZE_URL:
				this.window.minimize();
				return;
			case CRASH_MAXIMIZE_URL:
				if (this.window.isMaximized()) this.window.unmaximize();
				else this.window.maximize();
				return;
			case CRASH_CLOSE_URL:
				closeWindowFromUser(this.window);
				return;
		}
	}

	private layout(): void {
		if (this.window.isDestroyed()) return;
		const {width, height} = this.window.contentView.getBounds();
		const left = this.railWidth();
		this.backdrop.setBounds({x: 0, y: 0, width, height});
		if (this.railVisible) {
			const overlayWidth = Math.ceil(this.railOverlayWidth * this.scale);
			this.railView.setBounds({x: 0, y: 0, width: Math.min(width, left + overlayWidth), height});
		}
		const contentBounds = {x: left, y: 0, width: Math.max(0, width - left), height};
		this.activeView?.setBounds(contentBounds);
		this.crashView?.setBounds(contentBounds);
		for (const view of this.deps.backgroundViews()) {
			if (view !== this.activeView) view.setBounds(contentBounds);
		}
	}

	public fitBackgroundView(view: WebContentsView): void {
		if (this.window.isDestroyed() || view === this.activeView) return;
		const {width, height} = this.window.contentView.getBounds();
		const left = this.railWidth();
		view.setBounds({x: left, y: 0, width: Math.max(0, width - left), height});
	}
}
