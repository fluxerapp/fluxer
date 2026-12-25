// SPDX-License-Identifier: AGPL-3.0-or-later

import fs from 'node:fs';
import type {LinuxDesktopKind, LinuxSessionType} from '@electron/common/Types';

type SessionEnv = Readonly<Record<string, string | undefined>>;

function detectLinuxSessionType(env: SessionEnv, pathExists: (candidate: string) => boolean): LinuxSessionType {
	const sessionType = (env.XDG_SESSION_TYPE ?? '').trim().toLowerCase();
	if (sessionType === 'x11' || sessionType === 'wayland') return sessionType;
	const waylandDisplay = (env.WAYLAND_DISPLAY ?? '').trim();
	if (waylandDisplay.length > 0) {
		const runtimeDir = (env.XDG_RUNTIME_DIR ?? '').trim();
		let socketPath: string | null = null;
		if (waylandDisplay.startsWith('/')) {
			socketPath = waylandDisplay;
		} else if (runtimeDir.length > 0) {
			socketPath = `${runtimeDir.replace(/\/+$/, '')}/${waylandDisplay}`;
		}
		if (socketPath !== null && pathExists(socketPath)) return 'wayland';
	}
	if ((env.DISPLAY ?? '').trim().length > 0) return 'x11';
	return 'unknown';
}

function detectLinuxDesktop(env: SessionEnv): LinuxDesktopKind {
	const tokens = new Set((env.XDG_CURRENT_DESKTOP ?? '').split(':').map((token) => token.trim().toLowerCase()));
	if (tokens.has('kde')) return 'kde';
	if (tokens.has('hyprland') || (env.HYPRLAND_INSTANCE_SIGNATURE ?? '').trim().length > 0) return 'hyprland';
	if (tokens.has('gnome')) return 'gnome';
	return 'other';
}

function detectGamescopeSession(env: SessionEnv): boolean {
	const tokens = (env.XDG_CURRENT_DESKTOP ?? '').split(':').map((token) => token.trim().toLowerCase());
	return tokens.includes('gamescope') || (env.GAMESCOPE_WAYLAND_DISPLAY ?? '').trim().length > 0;
}

export function isKdePlasma5Session(env: SessionEnv): boolean {
	return (env.KDE_SESSION_VERSION ?? '').trim() === '5';
}

function pathExists(candidate: string): boolean {
	try {
		return fs.existsSync(candidate);
	} catch {
		return false;
	}
}

export function getLinuxSessionType(): LinuxSessionType {
	if (process.platform !== 'linux') return 'unknown';
	return detectLinuxSessionType(process.env, pathExists);
}

export function isWaylandSession(): boolean {
	return getLinuxSessionType() === 'wayland';
}

export function isX11Session(): boolean {
	return getLinuxSessionType() === 'x11';
}

export function isGamescopeSession(): boolean {
	if (process.platform !== 'linux') return false;
	return detectGamescopeSession(process.env);
}

export function getLinuxDesktop(): LinuxDesktopKind {
	return detectLinuxDesktop(process.env);
}
