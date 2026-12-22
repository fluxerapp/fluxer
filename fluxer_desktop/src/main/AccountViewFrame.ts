// SPDX-License-Identifier: AGPL-3.0-or-later

import fs from 'node:fs';
import {WINDOW_SHOWN_CHANGE_CHANNEL} from '@electron/common/Constants';
import {createChildLogger} from '@electron/common/Logger';
import {createShellDocumentView, installShellSession} from '@electron/main/AccountViewSession';
import {getDesktopDistributionPath} from '@electron/main/DesktopDistributionPath';
import {t} from '@electron/main/MainI18n';
import {ShellOverlay} from '@electron/main/ShellOverlay';
import {
	applyTitlebarScale,
	closeWindowFromUser,
	getActiveUseNativeTitleBar,
	getAppViewBackgroundColor,
	leaveWindowsHtmlFullscreenChromeGuard,
} from '@electron/main/Window';
import {isWindowShown} from '@electron/main/WindowShown';
import {
	DESKTOP_STRIP_CHANNELS,
	DESKTOP_TABS_RAIL_DOCUMENT,
	DESKTOP_TABS_STRIP_DOCUMENT,
} from '@fluxer/desktop_ipc/src/DesktopTabsContract';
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

function exitRendererFullscreen(view: WebContentsView): void {
	if (view.webContents.isDestroyed()) return;
	void view.webContents
		.executeJavaScript('if (document.fullscreenElement !== null) void document.exitFullscreen().catch(() => {});', true)
		.catch(() => undefined);
}

export const RAIL_WIDTH = 56;
const RAIL_PARTITION = 'fluxer-shell-rail';
const STRIP_PARTITION = 'fluxer-shell-strip';
const RAIL_CRASH_WINDOW_MS = 60_000;
const RAIL_CRASH_RELOAD_LIMIT = 3;
const SWAP_TIMEOUT_MS = 150;
const STRIP_OVERLAY_CONFIRM_TIMEOUT_MS = 2000;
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
	readonly onStripReady: (contents: Electron.WebContents) => void;
	readonly onStripGone: () => void;
	readonly onStripGaveUp: () => void;
	readonly onWindowState: () => void;
	readonly onLayout: (railVisible: boolean) => void;
	readonly backgroundViews: () => ReadonlyArray<WebContentsView>;
}

function recentCrashes(times: ReadonlyArray<number>): Array<number> {
	const now = Date.now();
	return [...times.filter((at) => now - at < RAIL_CRASH_WINDOW_MS), now];
}

export class AccountViewFrame {
	private readonly backdrop = new View();
	private background: string;
	private windowBackgroundStale = true;
	private readonly railView: WebContentsView;
	public readonly overlay: ShellOverlay;
	private stripView: WebContentsView | null = null;
	private crashView: WebContentsView | null = null;
	private activeView: WebContentsView | null = null;
	private readonly onScreen = new Set<WebContentsView>();
	private railVisible = false;
	private railOverlayWidth = 0;
	private stripOverlayHeight = 0;
	private stripOverlayTimer: NodeJS.Timeout | null = null;
	private scale = 1;
	private railCrashTimes: Array<number> = [];
	private stripCrashTimes: Array<number> = [];
	private crashVisible = false;
	private windowFullScreen: boolean;
	private fullscreenView: WebContentsView | null = null;
	private fullscreenRestoresWindowed = false;

	public constructor(
		private readonly window: BrowserWindow,
		private readonly deps: AccountViewFrameDependencies,
	) {
		this.windowFullScreen = window.isFullScreen();
		this.background = getAppViewBackgroundColor(deps.theme());
		this.backdrop.setBackgroundColor(this.background);
		window.contentView.addChildView(this.backdrop, 0);
		this.overlay = new ShellOverlay(window);
		this.railView = createShellDocumentView(RAIL_PARTITION, 'rail.cjs', DESKTOP_TABS_RAIL_DOCUMENT);
		const railContents = this.railView.webContents;
		railContents.on('render-process-gone', (_event, details) => {
			this.railCrashTimes = recentCrashes(this.railCrashTimes);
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
		window.contentView.on('bounds-changed', () => {
			this.overlay.close();
			this.dismissStripOverlay();
			this.layout();
		});
		window.on('maximize', () => this.onWindowState());
		window.on('unmaximize', () => this.onWindowState());
		window.on('blur', () => {
			this.overlay.close();
			this.dismissStripOverlay();
		});
		window.on('enter-full-screen', () => this.settleWindowFullScreen());
		window.on('leave-full-screen', () => {
			this.settleWindowFullScreen();
			this.syncWindowBackground();
			if (this.fullscreenView !== null) exitRendererFullscreen(this.fullscreenView);
		});
		window.on('focus', () => {
			if (this.activeView !== null && !this.activeView.webContents.isDestroyed()) {
				this.activeView.webContents.focus();
			}
		});
	}

	private settleWindowFullScreen(): void {
		setImmediate(() => {
			if (!this.window.isDestroyed()) this.windowFullScreen = this.window.isFullScreen();
		});
	}

	public enterHtmlFullscreen(view: WebContentsView): void {
		if (view !== this.activeView) {
			exitRendererFullscreen(view);
			return;
		}
		if (this.fullscreenView === view) return;
		this.fullscreenView = view;
		this.fullscreenRestoresWindowed = !this.windowFullScreen;
		this.overlay.close();
		this.dismissStripOverlay();
		this.layout();
	}

	public leaveHtmlFullscreen(view: WebContentsView): void {
		if (this.fullscreenView !== view) return;
		this.fullscreenView = null;
		this.layout();
	}

	private abandonHtmlFullscreen(): void {
		const view = this.fullscreenView;
		if (view === null) return;
		this.fullscreenView = null;
		if (this.window.isDestroyed()) return;
		leaveWindowsHtmlFullscreenChromeGuard(this.window);
		if (this.fullscreenRestoresWindowed) this.window.setFullScreen(false);
		exitRendererFullscreen(view);
		this.layout();
	}

	private onWindowState(): void {
		this.refreshCrashPanel();
		this.deps.onWindowState();
	}

	public get railContents(): Electron.WebContents {
		return this.railView.webContents;
	}

	public get uiScale(): number {
		return this.scale;
	}

	public get stripContents(): Electron.WebContents | null {
		const contents = this.stripView?.webContents;
		return contents === undefined || contents.isDestroyed() ? null : contents;
	}

	public setUiScale(scale: number): void {
		if (this.scale === scale) return;
		this.scale = scale;
		if (!this.railView.webContents.isDestroyed()) this.railView.webContents.setZoomFactor(scale);
		this.stripContents?.setZoomFactor(scale);
		this.overlay.setUiScale(scale);
		applyTitlebarScale(this.window, scale);
		this.layout();
	}

	private railWidth(): number {
		return this.railVisible && this.fullscreenView === null ? Math.round(RAIL_WIDTH * this.scale) : 0;
	}

	private stripHeight(): number {
		return this.stripView === null || this.fullscreenView !== null ? 0 : Math.round(TITLEBAR_HEIGHT * this.scale);
	}

	public setStripEnabled(enabled: boolean): void {
		if ((this.stripView !== null) === enabled) return;
		if (!enabled) {
			const view = this.stripView;
			this.stripView = null;
			this.dropStripOverlay();
			if (view !== null) {
				this.window.contentView.removeChildView(view);
				if (!view.webContents.isDestroyed()) view.webContents.close();
			}
			this.layout();
			return;
		}
		const view = createShellDocumentView(STRIP_PARTITION, 'strip.cjs', DESKTOP_TABS_STRIP_DOCUMENT);
		const contents = view.webContents;
		contents.on('render-process-gone', (_event, details) => {
			if (this.stripView !== view) return;
			this.stripCrashTimes = recentCrashes(this.stripCrashTimes);
			this.dropStripOverlay();
			this.layout();
			this.deps.onStripGone();
			if (this.stripCrashTimes.length > RAIL_CRASH_RELOAD_LIMIT) {
				log.error('The tab strip renderer keeps stopping, leaving global tabs', {reason: details.reason});
				this.deps.onStripGaveUp();
				return;
			}
			log.warn('The tab strip renderer stopped, reloading only the strip', {reason: details.reason});
			if (!contents.isDestroyed()) contents.reload();
		});
		contents.on('did-finish-load', () => {
			if (this.stripView !== view) return;
			contents.setZoomFactor(this.scale);
			this.deps.onStripReady(contents);
		});
		this.stripView = view;
		this.stripCrashTimes = [];
		this.raiseShellViews();
		this.layout();
	}

	public setStripOverlayHeight(height: number): void {
		if (this.stripView === null) return;
		this.clearStripOverlayTimer();
		if (height > 0) {
			this.stripOverlayTimer = setTimeout(() => {
				log.warn('The tab strip did not confirm its overlay in time, closing it');
				this.dismissStripOverlay();
			}, STRIP_OVERLAY_CONFIRM_TIMEOUT_MS);
		}
		if (this.stripOverlayHeight === height) return;
		this.stripOverlayHeight = height;
		this.layout();
	}

	public confirmStripOverlay(height: number): void {
		if (height === this.stripOverlayHeight) this.clearStripOverlayTimer();
	}

	private clearStripOverlayTimer(): void {
		if (this.stripOverlayTimer === null) return;
		clearTimeout(this.stripOverlayTimer);
		this.stripOverlayTimer = null;
	}

	private dropStripOverlay(): boolean {
		this.clearStripOverlayTimer();
		if (this.stripOverlayHeight === 0) return false;
		this.stripOverlayHeight = 0;
		return true;
	}

	private dismissStripOverlay(): void {
		if (!this.dropStripOverlay()) return;
		this.layout();
		this.stripContents?.send(DESKTOP_STRIP_CHANNELS.overlayDismissed);
	}

	public focusStrip(): void {
		if (this.fullscreenView === null) this.stripContents?.focus();
	}

	public reloadStrip(): void {
		this.stripCrashTimes = [];
		this.dropStripOverlay();
		this.stripContents?.reload();
	}

	private raiseShellViews(): void {
		if (this.stripView !== null) this.window.contentView.addChildView(this.stripView);
		if (this.railVisible && this.railOverlayWidth > 0) this.window.contentView.addChildView(this.railView);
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

	public show(view: WebContentsView | null, crashed: boolean, painted: Promise<void> | null = null): void {
		this.overlay.close();
		this.dismissStripOverlay();
		if (this.fullscreenView !== view) this.abandonHtmlFullscreen();
		const previous = this.activeView;
		this.activeView = view;
		const swap = painted !== null && view !== null && !crashed && previous !== null && previous !== view;
		if (view !== null) {
			view.setVisible(true);
			const children = this.window.contentView.children;
			const below = swap ? children.indexOf(previous) : -1;
			if (below === -1) this.window.contentView.addChildView(view);
			else this.window.contentView.addChildView(view, below);
			this.onScreen.add(view);
			if (previous !== view) sendWindowShown(view, isWindowShown(this.window));
		}
		this.setCrashPanel(crashed);
		this.raiseShellViews();
		this.layout();
		if (!swap) {
			this.finishShow(view, crashed);
			return;
		}
		let timer: NodeJS.Timeout | null = null;
		const timeout = new Promise<void>((resolve) => {
			timer = setTimeout(resolve, SWAP_TIMEOUT_MS);
		});
		void Promise.race([painted, timeout]).then(() => {
			if (timer !== null) clearTimeout(timer);
			if (this.activeView === view) this.finishShow(view, false);
		});
	}

	private finishShow(view: WebContentsView | null, crashed: boolean): void {
		for (const shown of [...this.onScreen]) {
			if (shown !== view) this.moveToBackground(shown);
		}
		if (view !== null && !crashed && this.window.isFocused() && !view.webContents.isDestroyed()) {
			view.webContents.focus();
		}
	}

	public detach(view: WebContentsView): void {
		if (this.fullscreenView === view) this.abandonHtmlFullscreen();
		if (this.activeView === view) {
			this.activeView = null;
		}
		this.moveToBackground(view);
	}

	private moveToBackground(view: WebContentsView): void {
		this.onScreen.delete(view);
		if (this.window.isDestroyed()) return;
		view.setVisible(false);
		this.window.contentView.removeChildView(view);
		sendWindowShown(view, false);
	}

	public focusRail(): void {
		if (this.railVisible && this.fullscreenView === null && !this.railView.webContents.isDestroyed()) {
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
		this.overlay.dispose();
		this.setStripEnabled(false);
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

	private contentBounds(): Electron.Rectangle {
		const {width, height} = this.window.contentView.getBounds();
		const left = this.railWidth();
		const top = Math.min(height, this.stripHeight());
		return {x: left, y: top, width: Math.max(0, width - left), height: Math.max(0, height - top)};
	}

	private layout(): void {
		if (this.window.isDestroyed()) return;
		const {width, height} = this.window.contentView.getBounds();
		const left = this.railWidth();
		const chromeVisible = this.fullscreenView === null;
		this.backdrop.setBounds({x: 0, y: 0, width, height});
		this.railView.setVisible(chromeVisible);
		this.stripView?.setVisible(chromeVisible);
		if (this.railVisible) {
			const overlayWidth = Math.ceil(this.railOverlayWidth * this.scale);
			this.railView.setBounds({x: 0, y: 0, width: Math.min(width, left + overlayWidth), height});
		}
		const stripHeight = this.stripHeight() + Math.ceil(this.stripOverlayHeight * this.scale);
		this.stripView?.setBounds({x: left, y: 0, width: Math.max(0, width - left), height: Math.min(height, stripHeight)});
		const contentBounds = this.contentBounds();
		this.activeView?.setBounds(contentBounds);
		this.crashView?.setBounds(contentBounds);
		for (const view of this.deps.backgroundViews()) {
			if (view !== this.activeView) view.setBounds(contentBounds);
		}
	}

	public fitBackgroundView(view: WebContentsView): void {
		if (this.window.isDestroyed() || view === this.activeView) return;
		view.setBounds(this.contentBounds());
	}
}
