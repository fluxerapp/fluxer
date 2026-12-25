// SPDX-License-Identifier: AGPL-3.0-or-later

export const DESKTOP_CAPABILITY_MANIFEST_CHANNEL = 'desktop-capability-manifest:get';
export const DESKTOP_APP_LAUNCH_ID_CHANNEL = 'desktop-app-launch-id:get';

export interface DesktopCapabilityManifest {
	readonly appStore: boolean;
	readonly gatewaySocket: boolean;
	readonly youtubeNoCookie: boolean;
	readonly tabs: boolean;
	readonly fluxerVoiceNative: boolean;
	readonly fluxerVoiceNativeRequired: boolean;
}

export const UNAVAILABLE_DESKTOP_CAPABILITY_MANIFEST: DesktopCapabilityManifest = Object.freeze({
	appStore: false,
	gatewaySocket: false,
	youtubeNoCookie: true,
	tabs: false,
	fluxerVoiceNative: false,
	fluxerVoiceNativeRequired: false,
});

export interface DesktopCapabilityManifestRequest {
	readonly fluxerVoiceNativeGrant: boolean;
}

export function readDesktopCapabilityManifestRequest(value: unknown): DesktopCapabilityManifestRequest {
	const grant =
		typeof value === 'object' &&
		value !== null &&
		(value as {fluxerVoiceNativeGrant?: unknown}).fluxerVoiceNativeGrant === true;
	return {fluxerVoiceNativeGrant: grant};
}
