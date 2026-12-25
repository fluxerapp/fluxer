// SPDX-License-Identifier: AGPL-3.0-or-later

import type {
	DesktopCapabilityManifest,
	DesktopCapabilityManifestRequest,
} from '@fluxer/desktop_ipc/src/CapabilityManifest';

export type InProcessCapabilities = Omit<DesktopCapabilityManifest, 'fluxerVoiceNative' | 'fluxerVoiceNativeRequired'>;

export interface DesktopCapabilityManifestCacheDependencies {
	readonly inProcess: () => InProcessCapabilities;
	readonly nativeRequired: () => boolean;
	readonly resolveNative: () => Promise<boolean>;
	readonly logManifest: (manifest: DesktopCapabilityManifest) => void;
}

export class DesktopCapabilityManifestCache {
	private webManifest: DesktopCapabilityManifest | null = null;
	private nativeManifest: Promise<DesktopCapabilityManifest> | null = null;

	constructor(private readonly deps: DesktopCapabilityManifestCacheDependencies) {}

	resolve(request: DesktopCapabilityManifestRequest): DesktopCapabilityManifest | Promise<DesktopCapabilityManifest> {
		const nativeRequired = this.deps.nativeRequired();
		if (!request.fluxerVoiceNativeGrant && !nativeRequired) {
			if (this.webManifest === null) {
				const manifest = {...this.deps.inProcess(), fluxerVoiceNative: false, fluxerVoiceNativeRequired: false};
				this.webManifest = manifest;
				this.deps.logManifest(manifest);
			}
			return this.webManifest;
		}
		this.nativeManifest ??= this.deps.resolveNative().then((fluxerVoiceNative) => {
			const manifest = {...this.deps.inProcess(), fluxerVoiceNative, fluxerVoiceNativeRequired: nativeRequired};
			this.deps.logManifest(manifest);
			return manifest;
		});
		return this.nativeManifest;
	}
}
