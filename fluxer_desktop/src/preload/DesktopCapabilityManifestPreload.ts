// SPDX-License-Identifier: AGPL-3.0-or-later

import {readExactPlainRecord} from '@electron/common/PlainRecord';
import type {DesktopCapabilityManifest} from '@fluxer/desktop_ipc/src/CapabilityManifest';

const DESKTOP_CAPABILITY_MANIFEST_KEYS = Object.freeze([
	'appStore',
	'gatewaySocket',
	'youtubeNoCookie',
	'tabs',
	'fluxerVoiceNative',
	'fluxerVoiceNativeRequired',
] as const);

const PREVIOUS_SHELL_DESKTOP_CAPABILITY_MANIFEST_KEYS = Object.freeze([
	'appStore',
	'gatewaySocket',
	'youtubeNoCookie',
	'tabs',
] as const);

export class DesktopCapabilityManifestContractError extends TypeError {
	public constructor(reason: string, options?: ErrorOptions) {
		super(`Desktop capability manifest contract violation: ${reason}`, options);
		this.name = 'DesktopCapabilityManifestContractError';
	}
}

type DesktopCapabilityManifestReading =
	| {readonly kind: 'current'; readonly manifest: DesktopCapabilityManifest}
	| {readonly kind: 'shell-updated-while-running'};

function isPreviousShellDesktopCapabilityManifest(value: unknown): boolean {
	const manifest = readExactPlainRecord({value, expectedKeys: PREVIOUS_SHELL_DESKTOP_CAPABILITY_MANIFEST_KEYS});
	return (
		manifest !== null &&
		PREVIOUS_SHELL_DESKTOP_CAPABILITY_MANIFEST_KEYS.every((key) => typeof manifest[key] === 'boolean')
	);
}

export function readDesktopCapabilityManifestResponse(value: unknown): DesktopCapabilityManifestReading {
	if (isPreviousShellDesktopCapabilityManifest(value)) {
		return {kind: 'shell-updated-while-running'};
	}
	const manifest = readExactPlainRecord({value, expectedKeys: DESKTOP_CAPABILITY_MANIFEST_KEYS});
	if (manifest === null) {
		throw new DesktopCapabilityManifestContractError(
			'the main process response must be a plain object with exactly appStore, gatewaySocket, youtubeNoCookie, tabs, fluxerVoiceNative and fluxerVoiceNativeRequired',
		);
	}
	if (typeof manifest.appStore !== 'boolean') {
		throw new DesktopCapabilityManifestContractError('appStore must be a boolean');
	}
	if (typeof manifest.gatewaySocket !== 'boolean') {
		throw new DesktopCapabilityManifestContractError('gatewaySocket must be a boolean');
	}
	if (typeof manifest.youtubeNoCookie !== 'boolean') {
		throw new DesktopCapabilityManifestContractError('youtubeNoCookie must be a boolean');
	}
	if (typeof manifest.tabs !== 'boolean') {
		throw new DesktopCapabilityManifestContractError('tabs must be a boolean');
	}
	if (typeof manifest.fluxerVoiceNative !== 'boolean') {
		throw new DesktopCapabilityManifestContractError('fluxerVoiceNative must be a boolean');
	}
	if (typeof manifest.fluxerVoiceNativeRequired !== 'boolean') {
		throw new DesktopCapabilityManifestContractError('fluxerVoiceNativeRequired must be a boolean');
	}
	return {
		kind: 'current',
		manifest: {
			appStore: manifest.appStore,
			gatewaySocket: manifest.gatewaySocket,
			youtubeNoCookie: manifest.youtubeNoCookie,
			tabs: manifest.tabs,
			fluxerVoiceNative: manifest.fluxerVoiceNative,
			fluxerVoiceNativeRequired: manifest.fluxerVoiceNativeRequired,
		},
	};
}
