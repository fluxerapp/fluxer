// SPDX-License-Identifier: AGPL-3.0-or-later

export interface FluxerVoicePrewarmTarget {
	readonly guildEnrolled: boolean;
	readonly voiceStates: ReadonlyArray<{readonly fluxer_voice?: boolean}>;
}

export interface FluxerVoiceEarlyOpenTarget extends FluxerVoicePrewarmTarget {
	readonly joinGateOpen: boolean;
}

export interface VoiceAudioDeviceWarmGate {
	readonly signedIn: boolean;
	readonly voiceViewInSight: boolean;
	readonly nativeEngine: boolean;
}

export const FLUXER_VOICE_GRANT_MEMORY_MAX = 64;

export function fluxerVoiceNativeBridgePresent(electron: object): boolean {
	const bridge = (electron as {fluxerVoice?: unknown}).fluxerVoice;
	if (typeof bridge !== 'object' || bridge === null) return false;
	const candidate = bridge as Record<string, unknown>;
	return typeof candidate.requestPort === 'function' && typeof candidate.onHostExit === 'function';
}

export function fluxerVoiceNativeProbePassed(electron: object): boolean {
	const capabilities = (electron as {capabilities?: unknown}).capabilities;
	return (
		typeof capabilities === 'object' &&
		capabilities !== null &&
		(capabilities as {fluxerVoiceNative?: unknown}).fluxerVoiceNative === true
	);
}

export function fluxerVoiceNativeRequired(electron: unknown): boolean {
	if (typeof electron !== 'object' || electron === null) return false;
	const capabilities = (electron as {capabilities?: unknown}).capabilities;
	return (
		typeof capabilities === 'object' &&
		capabilities !== null &&
		(capabilities as {fluxerVoiceNativeRequired?: unknown}).fluxerVoiceNativeRequired === true
	);
}

export function fluxerVoiceNativeDesktopAvailable(electron: unknown): boolean {
	if (typeof electron !== 'object' || electron === null) return false;
	return fluxerVoiceNativeBridgePresent(electron) && fluxerVoiceNativeProbePassed(electron);
}

function targetRunsFluxerVoice(target: FluxerVoicePrewarmTarget): boolean {
	return target.guildEnrolled || target.voiceStates.some((voiceState) => voiceState.fluxer_voice === true);
}

export class FluxerVoicePrewarmPolicy {
	private granted = false;
	private readonly grants = new Map<string, boolean>();

	noteGrant(channelId: string, fluxerVoice: boolean): void {
		if (fluxerVoice) this.granted = true;
		this.grants.delete(channelId);
		this.grants.set(channelId, fluxerVoice);
		if (this.grants.size > FLUXER_VOICE_GRANT_MEMORY_MAX) {
			const oldest = this.grants.keys().next().value;
			if (oldest !== undefined) this.grants.delete(oldest);
		}
	}

	shouldPrewarm(target: FluxerVoicePrewarmTarget): boolean {
		return this.granted || targetRunsFluxerVoice(target);
	}

	shouldWarmAudioDevices(gate: VoiceAudioDeviceWarmGate): boolean {
		return gate.signedIn && gate.voiceViewInSight && !gate.nativeEngine;
	}

	expectsFluxerVoice(channelId: string, target: FluxerVoiceEarlyOpenTarget): boolean {
		if (!target.joinGateOpen) return false;
		return this.grants.get(channelId) ?? targetRunsFluxerVoice(target);
	}
}

export const fluxerVoicePrewarmPolicy = new FluxerVoicePrewarmPolicy();
