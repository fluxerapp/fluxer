// SPDX-License-Identifier: AGPL-3.0-or-later

import fs from 'node:fs';
import path from 'node:path';
import {BUILD_CHANNEL, type BuildChannel} from '@electron/common/BuildChannel';
import {isPortableMode} from '@electron/common/UserDataPath';
import {type AppImageTarget, isRunningFromAppImage, resolveAppImageTarget} from '@electron/main/AppImageUpdate';
import {isUpdateCheckDisabledForLaunch} from '@electron/main/LaunchOptions';
import {isFlatpakRuntime} from '@electron/main/LinuxSandbox';
import {type PortableTarget, resolvePortableTarget} from '@electron/main/PortableUpdate';
import {app} from 'electron';

export const ShellUpdateCapability = Object.freeze({
	SELF_UPDATE: 'self-update',
	MANUAL_DOWNLOAD: 'manual-download',
	MANAGED_PACKAGE: 'managed-package',
} as const);

export type ShellUpdateCapability = (typeof ShellUpdateCapability)[keyof typeof ShellUpdateCapability];

export type ShellUpdatePlan =
	| {readonly capability: typeof ShellUpdateCapability.SELF_UPDATE; readonly updater: 'velopack' | 'electron'}
	| {
			readonly capability: typeof ShellUpdateCapability.SELF_UPDATE;
			readonly updater: 'appimage';
			readonly target: AppImageTarget;
	  }
	| {
			readonly capability: typeof ShellUpdateCapability.SELF_UPDATE;
			readonly updater: 'portable';
			readonly target: PortableTarget;
	  }
	| {readonly capability: typeof ShellUpdateCapability.MANUAL_DOWNLOAD; readonly reason: 'platform' | 'unpackaged'}
	| {
			readonly capability: typeof ShellUpdateCapability.MANAGED_PACKAGE;
			readonly manager: 'packager' | 'flatpak' | 'snap' | 'system';
	  };

export type ShellUpdateSource = 'app' | 'download' | 'package-manager';

interface ShellUpdateRuntime {
	readonly channel: BuildChannel;
	readonly packaged: boolean;
	readonly portable: boolean;
	readonly updateCheckDisabled: boolean;
	readonly flatpak: boolean;
	readonly snap: boolean;
	readonly appImage: AppImageTarget | null;
	readonly portableTarget: PortableTarget | null;
	readonly installWritable: boolean;
	readonly platform: NodeJS.Platform;
}

function decideShellUpdatePlan(runtime: ShellUpdateRuntime): ShellUpdatePlan {
	if (!runtime.packaged || runtime.channel === 'development') {
		return {capability: ShellUpdateCapability.MANUAL_DOWNLOAD, reason: 'unpackaged'};
	}
	if (runtime.updateCheckDisabled) {
		return {capability: ShellUpdateCapability.MANAGED_PACKAGE, manager: 'packager'};
	}
	if (runtime.flatpak) {
		return {capability: ShellUpdateCapability.MANAGED_PACKAGE, manager: 'flatpak'};
	}
	if (runtime.snap) {
		return {capability: ShellUpdateCapability.MANAGED_PACKAGE, manager: 'snap'};
	}
	if (runtime.platform === 'linux' && runtime.appImage != null) {
		return {capability: ShellUpdateCapability.SELF_UPDATE, updater: 'appimage', target: runtime.appImage};
	}
	if (runtime.portable && runtime.platform !== 'darwin') {
		if (runtime.portableTarget != null) {
			return {capability: ShellUpdateCapability.SELF_UPDATE, updater: 'portable', target: runtime.portableTarget};
		}
		return {capability: ShellUpdateCapability.MANUAL_DOWNLOAD, reason: 'platform'};
	}
	if (runtime.platform === 'linux') {
		if (!runtime.installWritable) {
			return {capability: ShellUpdateCapability.MANAGED_PACKAGE, manager: 'system'};
		}
		return {capability: ShellUpdateCapability.MANUAL_DOWNLOAD, reason: 'platform'};
	}
	if (runtime.platform === 'win32') {
		return {capability: ShellUpdateCapability.SELF_UPDATE, updater: 'velopack'};
	}
	if (runtime.platform === 'darwin') {
		return {capability: ShellUpdateCapability.SELF_UPDATE, updater: 'electron'};
	}
	return {capability: ShellUpdateCapability.MANUAL_DOWNLOAD, reason: 'platform'};
}

function resolveRunningAppImage(): AppImageTarget | null {
	if (process.platform !== 'linux' || !isRunningFromAppImage()) {
		return null;
	}
	const resolved = resolveAppImageTarget();
	return resolved.ok ? resolved.target : null;
}

function isRunningFromSnap(): boolean {
	const snapRoot = process.env.SNAP?.trim();
	if (process.platform !== 'linux' || !snapRoot || !process.env.SNAP_NAME) {
		return false;
	}
	const relative = path.relative(path.resolve(snapRoot), path.resolve(process.execPath));
	return relative.length > 0 && !relative.startsWith('..') && !path.isAbsolute(relative);
}

function isInstallDirectoryWritable(): boolean {
	try {
		fs.accessSync(path.dirname(process.execPath), fs.constants.W_OK);
		return true;
	} catch {
		return false;
	}
}

export function resolveShellUpdatePlan(): ShellUpdatePlan {
	const portable = isPortableMode();
	return decideShellUpdatePlan({
		channel: BUILD_CHANNEL,
		packaged: app.isPackaged,
		portable,
		updateCheckDisabled: isUpdateCheckDisabledForLaunch(),
		flatpak: isFlatpakRuntime(),
		snap: isRunningFromSnap(),
		appImage: resolveRunningAppImage(),
		portableTarget: portable ? resolvePortableTarget() : null,
		installWritable: process.platform !== 'linux' || isInstallDirectoryWritable(),
		platform: process.platform,
	});
}

export function resolveShellUpdateSource(): ShellUpdateSource {
	switch (resolveShellUpdatePlan().capability) {
		case ShellUpdateCapability.SELF_UPDATE:
			return 'app';
		case ShellUpdateCapability.MANAGED_PACKAGE:
			return 'package-manager';
		case ShellUpdateCapability.MANUAL_DOWNLOAD:
			return 'download';
	}
}
